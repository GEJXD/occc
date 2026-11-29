(* TACKY-level optimizations. Each pass is a pure function over an instruction
   list; [optimize_program] runs them to a fixed point. All constant arithmetic
   reuses Const_eval so folding matches the 32-bit semantics of the target. *)

open Tacky
module StringMap = Map.Make (String)
module StringSet = Set.Make (String)

(* Const_eval folds Ast operators; TACKY uses the same constructor names in a
   distinct type, so convert explicitly. *)
let to_ast_unop = function
  | Complement -> Ast.Complement
  | Negate -> Ast.Negate
  | Not -> Ast.Not

let to_ast_binop = function
  | Add -> Ast.Add
  | Subtract -> Ast.Subtract
  | Multiply -> Ast.Multiply
  | Divide -> Ast.Divide
  | Mod -> Ast.Mod
  | BitAnd -> Ast.BitAnd
  | BitOr -> Ast.BitOr
  | BitXor -> Ast.BitXor
  | ShiftLeft -> Ast.ShiftLeft
  | ShiftRight -> Ast.ShiftRight
  | Equal -> Ast.Equal
  | NotEqual -> Ast.NotEqual
  | LessThan -> Ast.LessThan
  | LessOrEqual -> Ast.LessOrEqual
  | GreaterThan -> Ast.GreaterThan
  | GreaterOrEqual -> Ast.GreaterOrEqual

(* ---- Constant folding and constant-branch simplification ---- *)

let fold_constants body =
  List.concat_map
    (fun instr ->
      match instr with
      | Unary { op; src = Constant (c, t); dst } ->
          let t' = if op = Not then Types.Int else t in
          [
            Copy
              { src = Constant (Const_eval.eval_unop (to_ast_unop op) c t, t'); dst };
          ]
      | Binary { op; src1 = Constant (a, t1); src2 = Constant (b, t2); dst } -> (
          let aop = to_ast_binop op in
          let t =
            if Const_eval.is_shift aop then t1 else Types.common_type t1 t2
          in
          let a = Types.normalize t a in
          let b = if Const_eval.is_shift aop then b else Types.normalize t b in
          match Const_eval.eval_binop aop a b t with
          | Some v ->
              [ Copy { src = Constant (v, Const_eval.result_type aop t); dst } ]
          | None -> [ instr ])
      | SignExtend { src = Constant (v, _); dst }
      | ZeroExtend { src = Constant (v, _); dst }
      | Truncate { src = Constant (v, _); dst } ->
          let t = type_of_val dst in
          [ Copy { src = Constant (Types.normalize t v, t); dst } ]
      | JumpIfZero (Constant (0L, _), l) -> [ Jump l ]
      | JumpIfZero (Constant _, _) -> []
      | JumpIfNotZero (Constant (0L, _), _) -> []
      | JumpIfNotZero (Constant _, l) -> [ Jump l ]
      | _ -> [ instr ])
    body

(* ---- Copy propagation ---- *)

let propagate_copies body =
  let map = ref StringMap.empty in
  let lookup v =
    match v with
    | Var x -> (
        match StringMap.find_opt x !map with Some v' -> v' | None -> v)
    | Constant _ -> v
  in
  let invalidate dst =
    map := StringMap.filter (fun k v -> k <> dst && v <> Var dst) !map
  in
  let clear () = map := StringMap.empty in
  let note_def dst = match dst with Var d -> invalidate d | _ -> () in
  let rewrite instr =
    match instr with
    | Copy { src; dst } ->
        let src' = lookup src in
        note_def dst;
        (match dst with
        | Var d when src' <> Var d && type_of_val src' = type_of_val dst ->
            (* never propagate across a type-changing copy: operand types
               drive instruction selection downstream *)
            map := StringMap.add d src' !map
        | _ -> ());
        Copy { src = src'; dst }
    | Unary { op; src; dst } ->
        let src' = lookup src in
        note_def dst;
        Unary { op; src = src'; dst }
    | Binary { op; src1; src2; dst } ->
        let s1 = lookup src1 in
        let s2 = lookup src2 in
        note_def dst;
        Binary { op; src1 = s1; src2 = s2; dst }
    | SignExtend { src; dst } ->
        let src' = lookup src in
        note_def dst;
        SignExtend { src = src'; dst }
    | ZeroExtend { src; dst } ->
        let src' = lookup src in
        note_def dst;
        ZeroExtend { src = src'; dst }
    | Truncate { src; dst } ->
        let src' = lookup src in
        note_def dst;
        Truncate { src = src'; dst }
    | FunCall { f; args; dst } ->
        let f' = lookup f in
        let args' = List.map lookup args in
        note_def dst;
        (* the callee may modify statics or anything reachable through a
           pointer *)
        clear ();
        FunCall { f = f'; args = args'; dst }
    | AddrOf { src; dst } ->
        note_def dst;
        AddrOf { src; dst }
    | Load { src; dst } ->
        let src' = lookup src in
        note_def dst;
        Load { src = src'; dst }
    | Store { src; dst } ->
        let src' = lookup src in
        let dst' = lookup dst in
        (* a store through a pointer may alias any address-taken variable *)
        clear ();
        Store { src = src'; dst = dst' }
    | AddPtr { ptr; index; scale; dst } ->
        let ptr' = lookup ptr in
        let index' = lookup index in
        note_def dst;
        AddPtr { ptr = ptr'; index = index'; scale; dst }
    | Return v -> Return (Option.map lookup v)
    | JumpIfZero (v, l) ->
        let v' = lookup v in
        clear ();
        JumpIfZero (v', l)
    | JumpIfNotZero (v, l) ->
        let v' = lookup v in
        clear ();
        JumpIfNotZero (v', l)
    | Jump l ->
        clear ();
        Jump l
    | Label l ->
        clear ();
        Label l
  in
  List.map rewrite body

(* ---- Unreachable code elimination ---- *)

let eliminate_unreachable body =
  (* drop instructions after an unconditional Jump/Return up to the next Label *)
  let rec drop_unreachable acc = function
    | [] -> List.rev acc
    | (Jump _ | Return _) as i :: rest ->
        let rec skip = function
          | [] -> []
          | Label _ :: _ as rest -> rest
          | _ :: rest -> skip rest
        in
        drop_unreachable (i :: acc) (skip rest)
    | i :: rest -> drop_unreachable (i :: acc) rest
  in
  let remove_dead_labels body =
    let refs =
      List.fold_left
        (fun acc i ->
          match i with
          | Jump l | JumpIfZero (_, l) | JumpIfNotZero (_, l) ->
              StringSet.add l acc
          | _ -> acc)
        StringSet.empty body
    in
    List.filter
      (function Label l -> StringSet.mem l refs | _ -> true)
      body
  in
  let remove_jump_to_next body =
    let rec go acc = function
      | [] -> List.rev acc
      | Jump l :: (Label l' :: _ as rest) when l = l' -> go acc rest
      | i :: rest -> go (i :: acc) rest
    in
    go [] body
  in
  let rec loop body =
    let body' =
      body |> drop_unreachable [] |> remove_dead_labels |> remove_jump_to_next
    in
    if body' = body then body else loop body'
  in
  loop body

(* ---- Dead store elimination (backward liveness) ---- *)

let eliminate_dead_stores body =
  let arr = Array.of_list body in
  let n = Array.length arr in
  if n = 0 then []
  else
    let label_idx =
      Array.fold_left
        (fun (i, acc) instr ->
          match instr with
          | Label l -> (i + 1, StringMap.add l i acc)
          | _ -> (i + 1, acc))
        (0, StringMap.empty) arr
      |> snd
    in
    let val_vars = function Var x -> [ x ] | Constant _ -> [] in
    let uses_defs instr =
      match instr with
      | Return v -> (Option.fold ~none:[] ~some:val_vars v, [])
      | Unary { src; dst; _ } -> (val_vars src, val_vars dst)
      | Binary { src1; src2; dst; _ } ->
          (val_vars src1 @ val_vars src2, val_vars dst)
      | Copy { src; dst } -> (val_vars src, val_vars dst)
      | SignExtend { src; dst } | ZeroExtend { src; dst } | Truncate { src; dst } ->
          (val_vars src, val_vars dst)
      | AddrOf { src; dst } -> ([ src ], val_vars dst)
      | Load { src; dst } -> (val_vars src, val_vars dst)
      | Store { src; dst } -> (val_vars src @ val_vars dst, [])
      | AddPtr { ptr; index; dst; _ } ->
          (val_vars ptr @ val_vars index, val_vars dst)
      | FunCall { f; args; dst } ->
          (val_vars f @ List.concat_map val_vars args, val_vars dst)
      | JumpIfZero (v, _) | JumpIfNotZero (v, _) -> (val_vars v, [])
      | Jump _ | Label _ -> ([], [])
    in
    let succ i =
      let fallthrough = if i + 1 < n then [ i + 1 ] else [] in
      match arr.(i) with
      | Jump l -> (
          match StringMap.find_opt l label_idx with
          | Some j -> [ j ]
          | None -> fallthrough)
      | JumpIfZero (_, l) | JumpIfNotZero (_, l) -> (
          match StringMap.find_opt l label_idx with
          | Some j -> j :: fallthrough
          | None -> fallthrough)
      | Return _ -> []
      | _ -> fallthrough
    in
    let live_in = Array.make n StringSet.empty in
    let live_out = Array.make n StringSet.empty in
    let changed = ref true in
    while !changed do
      changed := false;
      for i = n - 1 downto 0 do
        let out =
          List.fold_left
            (fun acc j -> StringSet.union acc live_in.(j))
            StringSet.empty (succ i)
        in
        let uses, defs = uses_defs arr.(i) in
        let ins =
          StringSet.union (StringSet.of_list uses)
            (StringSet.diff out (StringSet.of_list defs))
        in
        if
          (not (StringSet.equal out live_out.(i)))
          || not (StringSet.equal ins live_in.(i))
        then changed := true;
        live_out.(i) <- out;
        live_in.(i) <- ins
      done
    done;
    (* variables whose address is taken may be read or written through a
       pointer; never drop their stores *)
    let address_taken =
      Array.fold_left
        (fun acc instr ->
          match instr with
          | AddrOf { src; _ } -> StringSet.add src acc
          | _ -> acc)
        StringSet.empty arr
    in
    let keep i =
      match arr.(i) with
      | Copy { dst; _ } | Unary { dst; _ } | Binary { dst; _ }
      | SignExtend { dst; _ } | ZeroExtend { dst; _ } | Truncate { dst; _ }
      | AddPtr { dst; _ } -> (
          match dst with
          | Var d ->
              (* never drop stores to static variables: observable outside
                 the function *)
              StringSet.mem d live_out.(i)
              || Symbols.is_static d
              || StringSet.mem d address_taken
          | Constant _ -> true)
      | _ -> true
    in
    let result = ref [] in
    for i = n - 1 downto 0 do
      if keep i then result := arr.(i) :: !result
    done;
    !result

(* ---- Fixed-point driver ---- *)

let optimize_body body =
  let rec loop body =
    let body' =
      body
      |> fold_constants
      |> propagate_copies
      |> eliminate_unreachable
      |> eliminate_dead_stores
    in
    if body' = body then body else loop body'
  in
  loop body

let optimize_program (Program top_levels) =
  Program
    (List.map
       (function
         | Function f -> Function { f with body = optimize_body f.body }
         | StaticVariable _ as sv -> sv)
       top_levels)