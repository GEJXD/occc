(* TACKY-level optimizations. Each pass is a pure function over an instruction
   list; [optimize_program] runs them to a fixed point. Constant arithmetic
   reuses Const_eval so folding matches C semantics at the operands' types. *)

open Tacky
module StringMap = Map.Make (String)
module StringSet = Set.Make (String)
module IntSet = Set.Make (Int)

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

let invert_comparison = function
  | Equal -> NotEqual
  | NotEqual -> Equal
  | LessThan -> GreaterOrEqual
  | LessOrEqual -> GreaterThan
  | GreaterThan -> LessOrEqual
  | GreaterOrEqual -> LessThan
  | op -> op

let swap_comparison = function
  | LessThan -> GreaterThan
  | LessOrEqual -> GreaterOrEqual
  | GreaterThan -> LessThan
  | GreaterOrEqual -> LessOrEqual
  | op -> op

let is_comparison = function
  | Equal | NotEqual | LessThan | LessOrEqual | GreaterThan | GreaterOrEqual ->
      true
  | _ -> false

(* A variable a callee or a pointer store may change behind our back: statics
   and anything whose address is taken. Function symbols are immutable. *)
let is_mutable_var (ctx : Context.t) s =
  match Symbols.get_opt ctx.symbols s with
  | Some { attrs = Symbols.StaticAttr _; _ } -> true
  | _ -> Symbols.is_address_taken ctx.symbols s

let make_temp (ctx : Context.t) t =
  let name = Unique_ids.make_temporary ctx.ids in
  Symbols.add_automatic_var ctx.symbols name ~t;
  name

(* ---- Constant folding and constant-branch simplification ---- *)

let fold_constants (ctx : Context.t) body =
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
            if Const_eval.is_shift aop then t1 else Types.common_type ctx.types t1 t2
          in
          let a = Types.normalize t a in
          let b = if Const_eval.is_shift aop then b else Types.normalize t b in
          match Const_eval.eval_binop ctx.types aop a b t with
          | Some v ->
              [ Copy { src = Constant (v, Const_eval.result_type aop t); dst } ]
          | None -> [ instr ])
      | SignExtend { src = Constant (v, _); dst }
      | ZeroExtend { src = Constant (v, _); dst }
      | Truncate { src = Constant (v, _); dst } ->
          let t = type_of_val ctx.symbols dst in
          [ Copy { src = Constant (Types.normalize t v, t); dst } ]
      | JumpIfZero (Constant (0L, _), l) -> [ Jump l ]
      | JumpIfZero (Constant _, _) -> []
      | JumpIfNotZero (Constant (0L, _), _) -> []
      | JumpIfNotZero (Constant _, l) -> [ Jump l ]
      | _ -> [ instr ])
    body

(* ---- Algebraic simplification and strength reduction ---- *)

let is_power_of_two v = v > 0L && Int64.logand v (Int64.sub v 1L) = 0L

let log2_exact v =
  let rec go n acc = if n = 1L then acc else go (Int64.shift_right_logical n 1) (acc + 1) in
  go v 0

let all_ones t = Types.normalize t (-1L)

(* Rewrite one instruction using algebraic identities. [prev] is the preceding
   instruction (after earlier rewrites), used to fuse unary-not and conditional
   jumps with the comparison that feeds them. New temporaries are registered in
   the symbol table like tacky_gen's. *)
let simplify_instruction (ctx : Context.t) prev instr =
  match instr with
  | Binary { op; src1; src2; dst } -> (
      let t = type_of_val ctx.symbols src1 in
      let width = 8 * Types.size ctx.types t in
      let signed = Types.is_signed t in
      let copy src = [ Copy { src; dst } ] in
      let const v = [ Copy { src = Constant (Types.normalize t v, t); dst } ] in
      match (op, src1, src2) with
      (* identities *)
      | Add, _, Constant (0L, _) -> copy src1
      | Add, Constant (0L, _), _ -> copy src2
      | Subtract, _, Constant (0L, _) -> copy src1
      | Subtract, Var a, Var b when a = b -> const 0L
      | Multiply, _, Constant (1L, _) -> copy src1
      | Multiply, Constant (1L, _), _ -> copy src2
      | Multiply, _, Constant (0L, _) | Multiply, Constant (0L, _), _ ->
          const 0L
      | Multiply, _, Constant (v, _) when v = all_ones t ->
          [ Unary { op = Negate; src = src1; dst } ]
      | Multiply, Constant (v, _), _ when v = all_ones t ->
          [ Unary { op = Negate; src = src2; dst } ]
      | Divide, _, Constant (1L, _) -> copy src1
      | Divide, _, Constant (-1L, _) when signed ->
          [ Unary { op = Negate; src = src1; dst } ]
      | Mod, _, Constant (1L, _) -> const 0L
      | Mod, _, Constant (-1L, _) when signed -> const 0L
      | BitAnd, _, Constant (0L, _) | BitAnd, Constant (0L, _), _ -> const 0L
      | BitAnd, _, Constant (v, _) when v = all_ones t -> copy src1
      | BitAnd, Constant (v, _), _ when v = all_ones t -> copy src2
      | BitAnd, Var a, Var b when a = b -> copy src1
      | BitOr, _, Constant (0L, _) -> copy src1
      | BitOr, Constant (0L, _), _ -> copy src2
      | BitOr, _, Constant (v, _) when v = all_ones t -> const (-1L)
      | BitOr, Constant (v, _), _ when v = all_ones t -> const (-1L)
      | BitOr, Var a, Var b when a = b -> copy src1
      | BitXor, _, Constant (0L, _) -> copy src1
      | BitXor, Constant (0L, _), _ -> copy src2
      | BitXor, Var a, Var b when a = b -> const 0L
      | BitXor, _, Constant (v, _) when v = all_ones t ->
          [ Unary { op = Complement; src = src1; dst } ]
      | BitXor, Constant (v, _), _ when v = all_ones t ->
          [ Unary { op = Complement; src = src2; dst } ]
      | (ShiftLeft | ShiftRight), _, Constant (0L, _) -> copy src1
      (* multiply by a power of two becomes a shift *)
      | Multiply, _, Constant (c, _) when is_power_of_two c && log2_exact c < width ->
          [
            Binary
              { op = ShiftLeft; src1; src2 = Constant (Int64.of_int (log2_exact c), Types.Int); dst };
          ]
      | Multiply, Constant (c, _), _ when is_power_of_two c && log2_exact c < width ->
          [
            Binary
              { op = ShiftLeft; src1 = src2; src2 = Constant (Int64.of_int (log2_exact c), Types.Int); dst };
          ]
      (* unsigned division / remainder by a power of two *)
      | Divide, _, Constant (c, _)
        when (not signed) && is_power_of_two c && log2_exact c < width ->
          [
            Binary
              { op = ShiftRight; src1; src2 = Constant (Int64.of_int (log2_exact c), Types.Int); dst };
          ]
      | Mod, _, Constant (c, _)
        when (not signed) && is_power_of_two c && log2_exact c < width ->
          [
            Binary
              { op = BitAnd; src1; src2 = Constant (Int64.sub c 1L, t); dst };
          ]
      (* signed division by a power of two: round toward zero by biasing
         negative dividends with (2^k - 1) before the arithmetic shift *)
      | Divide, _, Constant (c, _)
        when signed && is_power_of_two c && log2_exact c < width ->
          let k = log2_exact c in
          let sign = make_temp ctx t in
          let mask = make_temp ctx t in
          let biased = make_temp ctx t in
          [
            Binary
              { op = ShiftRight; src1; src2 = Constant (Int64.of_int (width - 1), Types.Int); dst = Var sign };
            Binary
              { op = BitAnd; src1 = Var sign; src2 = Constant (Int64.sub c 1L, t); dst = Var mask };
            Binary { op = Add; src1; src2 = Var mask; dst = Var biased };
            Binary
              { op = ShiftRight; src1 = Var biased; src2 = Constant (Int64.of_int k, Types.Int); dst };
          ]
      (* signed remainder by a power of two:
         bias = (x >> (w-1)) & (2^k-1); r = ((x + bias) & (2^k-1)) - bias *)
      | Mod, _, Constant (c, _)
        when signed && is_power_of_two c && log2_exact c < width ->
          let sign = make_temp ctx t in
          let bias = make_temp ctx t in
          let biased = make_temp ctx t in
          let masked = make_temp ctx t in
          [
            Binary
              { op = ShiftRight; src1; src2 = Constant (Int64.of_int (width - 1), Types.Int); dst = Var sign };
            Binary
              { op = BitAnd; src1 = Var sign; src2 = Constant (Int64.sub c 1L, t); dst = Var bias };
            Binary { op = Add; src1; src2 = Var bias; dst = Var biased };
            Binary
              { op = BitAnd; src1 = Var biased; src2 = Constant (Int64.sub c 1L, t); dst = Var masked };
            Binary { op = Subtract; src1 = Var masked; src2 = Var bias; dst };
          ]
      (* self-comparisons are constant (no floating point on this target) *)
      | (Equal | LessOrEqual | GreaterOrEqual), Var a, Var b when a = b ->
          [ Copy { src = Constant (1L, Types.Int); dst } ]
      | (NotEqual | LessThan | GreaterThan), Var a, Var b when a = b ->
          [ Copy { src = Constant (0L, Types.Int); dst } ]
      (* keep constants on the right so codegen emits cmp $imm, reg *)
      | (Equal | NotEqual | LessThan | LessOrEqual | GreaterThan | GreaterOrEqual),
        Constant _, Var _ ->
          [ Binary { op = swap_comparison op; src1 = src2; src2 = src1; dst } ]
      | _ -> [ instr ])
  | Unary { op = Not; src = Var s; dst } -> (
      (* ! applied to a comparison result: invert the comparison instead *)
      match prev with
      | Some (Binary { op; src1; src2; dst = Var d }) when d = s && is_comparison op ->
          [ Binary { op = invert_comparison op; src1; src2; dst } ]
      | _ -> [ instr ])
  | Unary { op = Complement; src = Var s; dst } -> (
      match prev with
      | Some (Unary { op = Complement; src; dst = Var d }) when d = s ->
          [ Copy { src; dst } ]
      | _ -> [ instr ])
  | Unary { op = Negate; src = Var s; dst } -> (
      match prev with
      | Some (Unary { op = Negate; src; dst = Var d }) when d = s ->
          [ Copy { src; dst } ]
      | _ -> [ instr ])
  | JumpIfZero (Var s, l) -> (
      match prev with
      | Some (Unary { op = Not; src; dst = Var d }) when d = s ->
          [ JumpIfNotZero (src, l) ]
      | _ -> [ instr ])
  | JumpIfNotZero (Var s, l) -> (
      match prev with
      | Some (Unary { op = Not; src; dst = Var d }) when d = s ->
          [ JumpIfZero (src, l) ]
      | _ -> [ instr ])
  | AddPtr { ptr; index = Constant (0L, _); dst; _ } -> [ Copy { src = ptr; dst } ]
  | AddPtr { ptr; index = Constant (c, _); scale; dst } ->
      (* constant byte offset: a plain add, which codegen folds into lea *)
      let t = type_of_val ctx.symbols ptr in
      [
        Binary
          { op = Add; src1 = ptr; src2 = Constant (Int64.mul c (Int64.of_int scale), t); dst };
      ]
  (* Redundant integer conversions: a truncate to the same/wider width is a
     copy; an extend immediately truncated back to the source width cancels;
     same-direction extends chain into one. *)
  | Truncate { src; dst } ->
      let width v = Types.size ctx.types (type_of_val ctx.symbols v) in
      if width src <= width dst then [ Copy { src; dst } ]
      else begin
        match prev with
        | Some (SignExtend { src = a; dst = Var b })
        | Some (ZeroExtend { src = a; dst = Var b })
          when (match src with Var s -> s = b | Constant _ -> false)
               && width a = width dst ->
            [ Copy { src = a; dst } ]
        | _ -> [ instr ]
      end
  | SignExtend { src; dst } -> (
      match prev with
      | Some (SignExtend { src = a; dst = Var b })
        when (match src with Var s -> s = b | Constant _ -> false) ->
          [ SignExtend { src = a; dst } ]
      | _ -> [ instr ])
  | ZeroExtend { src; dst } -> (
      match prev with
      | Some (ZeroExtend { src = a; dst = Var b })
        when (match src with Var s -> s = b | Constant _ -> false) ->
          [ ZeroExtend { src = a; dst } ]
      | _ -> [ instr ])
  | _ -> [ instr ]

let simplify_algebra (ctx : Context.t) body =
  let rec go prev acc = function
    | [] -> List.rev acc
    | i :: rest ->
        let rewritten = simplify_instruction ctx prev i in
        let prev' = match List.rev rewritten with [] -> prev | last :: _ -> Some last in
        go prev' (List.rev_append rewritten acc) rest
  in
  go None [] body

(* ---- Copy / constant propagation (forward must-analysis) ----

   A map var -> value records copies and constants that hold on every path to
   a program point. Maps are intersected at merges; definitions kill entries;
   calls and pointer stores purge anything a callee or alias could change. *)

let propagate_copies (ctx : Context.t) body =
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
    let preds = Array.make n [] in
    for i = 0 to n - 1 do
      List.iter (fun j -> preds.(j) <- i :: preds.(j)) (succ i)
    done;
    let lookup m v =
      match v with
      | Var x -> (
          match StringMap.find_opt x m with Some v' -> v' | None -> v)
      | Constant _ -> v
    in
    let kill m dst =
      match dst with
      | Var d -> StringMap.filter (fun k v -> k <> d && v <> Var d) m
      | _ -> m
    in
    let trackable s = not (is_mutable_var ctx s) in
    let purge m =
      StringMap.filter
        (fun k v ->
          trackable k && match v with Var y -> trackable y | Constant _ -> true)
        m
    in
    let meet ms =
      match ms with
      | [] -> StringMap.empty
      | m0 :: rest ->
          List.fold_left
            (fun acc m ->
              StringMap.merge
                (fun _ a b ->
                  match (a, b) with Some x, Some y when x = y -> Some x | _ -> None)
                acc m)
            m0 rest
    in
    (* transfer: rewrite operands with the incoming map, produce the outgoing
       map and the rewritten instruction *)
    let transfer m instr =
      match instr with
      | Copy { src; dst } ->
          let src' = lookup m src in
          let m' = kill m dst in
          let m'' =
            match dst with
            | Var d
              when trackable d && src' <> Var d
                   && type_of_val ctx.symbols src' = type_of_val ctx.symbols dst
                   && (match src' with
                      | Var y -> trackable y
                      | Constant _ -> true) ->
                StringMap.add d src' m'
            | _ -> m'
          in
          (m'', Copy { src = src'; dst })
      | Unary { op; src; dst } ->
          (kill m dst, Unary { op; src = lookup m src; dst })
      | Binary { op; src1; src2; dst } ->
          ( kill m dst,
            Binary { op; src1 = lookup m src1; src2 = lookup m src2; dst } )
      | SignExtend { src; dst } ->
          (kill m dst, SignExtend { src = lookup m src; dst })
      | ZeroExtend { src; dst } ->
          (kill m dst, ZeroExtend { src = lookup m src; dst })
      | Truncate { src; dst } ->
          (kill m dst, Truncate { src = lookup m src; dst })
      | FunCall { f; args; dst } ->
          ( purge (kill m dst),
            FunCall { f = lookup m f; args = List.map (lookup m) args; dst } )
      | AddrOf { src; dst } -> (kill m dst, AddrOf { src; dst })
      | Load { src; dst } -> (kill m dst, Load { src = lookup m src; dst })
      | Store { src; dst } ->
          (purge m, Store { src = lookup m src; dst = lookup m dst })
      | AddPtr { ptr; index; scale; dst } ->
          ( kill m dst,
            AddPtr { ptr = lookup m ptr; index = lookup m index; scale; dst } )
      | Return v -> (m, Return (Option.map (lookup m) v))
      | JumpIfZero (v, l) -> (m, JumpIfZero (lookup m v, l))
      | JumpIfNotZero (v, l) -> (m, JumpIfNotZero (lookup m v, l))
      | Jump l -> (m, Jump l)
      | Label l -> (m, Label l)
      | Phi { dst; _ } -> (kill m dst, instr)
    in
    let in_maps = Array.make n StringMap.empty in
    let out_maps = Array.make n StringMap.empty in
    let changed = ref true in
    while !changed do
      changed := false;
      for i = 0 to n - 1 do
        let incoming = meet (List.map (fun p -> out_maps.(p)) preds.(i)) in
        let outgoing, _ = transfer incoming arr.(i) in
        if
          not (StringMap.equal Stdlib.( = ) incoming in_maps.(i))
          || not (StringMap.equal Stdlib.( = ) outgoing out_maps.(i))
        then changed := true;
        in_maps.(i) <- incoming;
        out_maps.(i) <- outgoing
      done
    done;
    Array.mapi (fun i instr -> snd (transfer in_maps.(i) instr)) arr
    |> Array.to_list

(* ---- Jump threading ----

   Retarget jumps through labels whose block is just another jump. *)

let thread_jumps (_ctx : Context.t) body =
  let arr = Array.of_list body in
  let n = Array.length arr in
  (* label -> the label its block unconditionally jumps to, if any *)
  let redirects =
    let m = ref StringMap.empty in
    for i = 0 to n - 1 do
      match arr.(i) with
      | Label l ->
          let rec skip_labels j =
            if j >= n then None
            else
              match arr.(j) with
              | Label _ -> skip_labels (j + 1)
              | Jump l' -> Some l'
              | _ -> None
          in
          (match skip_labels (i + 1) with
          | Some l' when l' <> l -> m := StringMap.add l l' !m
          | _ -> ())
      | _ -> ()
    done;
    !m
  in
  let resolve l =
    let rec go seen cur =
      if StringSet.mem cur seen then cur (* cycle: leave it alone *)
      else
        match StringMap.find_opt cur redirects with
        | Some next -> go (StringSet.add cur seen) next
        | None -> cur
    in
    go StringSet.empty l
  in
  Array.map
    (fun instr ->
      match instr with
      | Jump l -> Jump (resolve l)
      | JumpIfZero (v, l) -> JumpIfZero (v, resolve l)
      | JumpIfNotZero (v, l) -> JumpIfNotZero (v, resolve l)
      | i -> i)
    arr
  |> Array.to_list

(* ---- Unreachable code elimination ---- *)

let eliminate_unreachable (_ctx : Context.t) body =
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

(* ---- Loop rotation ----
   A top-tested loop whose guard is a single comparison becomes bottom-tested,
   removing the unconditional back-jump (one branch per iteration). *)

let instr_uses v instr =
  let has = function Var x -> x = v | Constant _ -> false in
  match instr with
  | Return o -> Option.fold ~none:false ~some:has o
  | Unary { src; _ } -> has src
  | Binary { src1; src2; _ } -> has src1 || has src2
  | Copy { src; _ } -> has src
  | SignExtend { src; _ } | ZeroExtend { src; _ } | Truncate { src; _ } -> has src
  | AddrOf { src; _ } -> src = v
  | Load { src; _ } -> has src
  | Store { src; dst } -> has src || has dst
  | AddPtr { ptr; index; _ } -> has ptr || has index
  | FunCall { f; args; _ } -> has f || List.exists has args
  | JumpIfZero (x, _) | JumpIfNotZero (x, _) -> has x
  | _ -> false

let rotate_loops (ctx : Context.t) body =
  let arr = Array.of_list body in
  let n = Array.length arr in
  let refs_to l =
    Array.fold_left
      (fun acc ins ->
        match ins with
        | Jump l' | JumpIfZero (_, l') | JumpIfNotZero (_, l') when l' = l -> acc + 1
        | _ -> acc)
      0 arr
  in
  let candidate i top cmp t bl exit_zero =
    let rec findj j =
      if j + 1 >= n then None
      else
        match (arr.(j), arr.(j + 1)) with
        | Jump l, Label bl' when l = top && bl' = bl -> Some j
        | _ -> findj (j + 1)
    in
    match findj (i + 3) with
    | None -> None
    | Some j ->
        let used_elsewhere =
          let rec chk k =
            if k >= n then false
            else if k = i + 1 || k = i + 2 then chk (k + 1)
            else if instr_uses t arr.(k) then true
            else chk (k + 1)
          in
          chk 0
        in
        if used_elsewhere || refs_to top <> 1 then None
        else Some (i, j, cmp, bl, exit_zero)
  in
  let rec scan i =
    if i + 2 >= n then None
    else
      match (arr.(i), arr.(i + 1), arr.(i + 2)) with
      | Label top, (Binary { op; dst = Var t; _ } as cmp), JumpIfZero (Var t', bl)
        when t' = t && is_comparison op -> (
          match candidate i top cmp t bl true with
          | Some r -> Some r
          | None -> scan (i + 1))
      | Label top, (Binary { op; dst = Var t; _ } as cmp), JumpIfNotZero (Var t', bl)
        when t' = t && is_comparison op -> (
          match candidate i top cmp t bl false with
          | Some r -> Some r
          | None -> scan (i + 1))
      | _ -> scan (i + 1)
  in
  match scan 0 with
  | None -> body
  | Some (i, j, cmp, bl, exit_zero) ->
      let op, src1, src2 =
        match cmp with
        | Binary { op; src1; src2; _ } -> (op, src1, src2)
        | _ -> failwith "Internal error: rotate guard"
      in
      let t2 = make_temp ctx Types.Int in
      let top = match arr.(i) with Label l -> l | _ -> failwith "Internal error" in
      let bottom =
        [
          Binary { op; src1; src2; dst = Var t2 };
          (if exit_zero then JumpIfNotZero (Var t2, top)
           else JumpIfZero (Var t2, top));
          Label bl;
        ]
      in
      let prefix = Array.sub arr 0 i |> Array.to_list in
      let guard = [ cmp; arr.(i + 2); Label top ] in
      let body_seg = Array.sub arr (i + 3) (j - i - 3) |> Array.to_list in
      let rest = Array.sub arr (j + 2) (n - j - 2) |> Array.to_list in
      prefix @ guard @ body_seg @ bottom @ rest

(* ---- Dead store elimination (backward liveness) ---- *)

let eliminate_dead_stores (ctx : Context.t) body =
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
      | Phi { dst; sources } ->
          (List.concat_map (fun (_, v) -> val_vars v) sources, val_vars dst)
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
              || Symbols.is_static ctx.symbols d
              || StringSet.mem d address_taken
          | Constant _ -> true)
      | _ -> true
    in
    let result = ref [] in
    for i = n - 1 downto 0 do
      if keep i then result := arr.(i) :: !result
    done;
    !result

(* ---- Common subexpression elimination, redundant load elimination and
   store-to-load forwarding (forward must-analysis) ----

   Pure computations and loads are keyed by their operands; a repeated
   expression reuses the earlier result. Any store or call invalidates loads
   (and expressions reading aliasable variables); a store forwards its value
   to a subsequent load of the same address. *)

type expr =
  | EUnary of unary_operator * tacky_val
  | EBinary of binary_operator * tacky_val * tacky_val
  | EAddPtr of tacky_val * tacky_val * int
  | EAddrOf of string
  | ELoad of tacky_val * Types.t
  | ESignExtend of tacky_val * Types.t
  | EZeroExtend of tacky_val * Types.t
  | ETruncate of tacky_val * Types.t

module ExprMap = Map.Make (struct
  type t = expr

  let compare = Stdlib.compare
end)

let expr_vals = function
  | EUnary (_, a) | ESignExtend (a, _) | EZeroExtend (a, _) | ETruncate (a, _)
  | ELoad (a, _) ->
      [ a ]
  | EBinary (_, a, b) | EAddPtr (a, b, _) -> [ a; b ]
  | EAddrOf _ -> []

let is_load_expr = function ELoad _ -> true | _ -> false

let expr_trackable (ctx : Context.t) e =
  List.for_all
    (function Var x -> not (is_mutable_var ctx x) | Constant _ -> true)
    (expr_vals e)

let expr_of_instr instr dst_t =
  match instr with
  | Unary { op; src; _ } -> Some (EUnary (op, src))
  | Binary { op; src1; src2; _ } -> Some (EBinary (op, src1, src2))
  | AddPtr { ptr; index; scale; _ } -> Some (EAddPtr (ptr, index, scale))
  | AddrOf { src; _ } -> Some (EAddrOf src)
  | Load { src; _ } -> Some (ELoad (src, dst_t))
  | SignExtend { src; _ } -> Some (ESignExtend (src, dst_t))
  | ZeroExtend { src; _ } -> Some (EZeroExtend (src, dst_t))
  | Truncate { src; _ } -> Some (ETruncate (src, dst_t))
  | _ -> None

let dst_of_instr = function
  | Unary { dst; _ } | Binary { dst; _ } | Copy { dst; _ }
  | SignExtend { dst; _ } | ZeroExtend { dst; _ } | Truncate { dst; _ }
  | AddrOf { dst; _ } | Load { dst; _ } | AddPtr { dst; _ } | FunCall { dst; _ } ->
      Some dst
  | _ -> None

let eliminate_redundant (ctx : Context.t) body =
  let arr = Array.of_list body in
  let n = Array.length arr in
  if n = 0 then []
  else
    let aliases = lazy (Alias.analyze ctx body) in
    let label_idx =
      Array.fold_left
        (fun (i, acc) instr ->
          match instr with
          | Label l -> (i + 1, StringMap.add l i acc)
          | _ -> (i + 1, acc))
        (0, StringMap.empty) arr
      |> snd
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
    let preds = Array.make n [] in
    for i = 0 to n - 1 do
      List.iter (fun j -> preds.(j) <- i :: preds.(j)) (succ i)
    done;
    let depends_on d e = List.exists (function Var x -> x = d | _ -> false) (expr_vals e) in
    let kill m dst =
      match dst with
      | Var d ->
          ExprMap.filter (fun e t -> t <> d && not (depends_on d e)) m
      | _ -> m
    in
    let invalidate_memory m =
      ExprMap.filter (fun e _ -> (not (is_load_expr e)) && expr_trackable ctx e) m
    in
    let define m dst =
      let m = kill m dst in
      match dst with Var d when is_mutable_var ctx d -> invalidate_memory m | _ -> m
    in
    let store m src dst =
      let t = type_of_val ctx.symbols src in
      let width = Types.size ctx.types t in
      let m =
        ExprMap.filter
          (fun e _ ->
            expr_trackable ctx e &&
            match e with
            | ELoad (address, load_type) ->
                Alias.disjoint (Lazy.force aliases) address (Types.size ctx.types load_type) dst width
            | _ -> true)
          m
      in
      let load = ELoad (dst, t) in
      match (dst, src) with
      | Var _, Var s when not (is_mutable_var ctx s) && expr_trackable ctx load ->
          ExprMap.add load s m
      | _ -> m
    in
    let meet ms =
      match ms with
      | [] -> ExprMap.empty
      | m0 :: rest ->
          List.fold_left
            (fun acc m ->
              ExprMap.merge
                (fun _ a b ->
                  match (a, b) with Some x, Some y when x = y -> Some x | _ -> None)
                acc m)
            m0 rest
    in
    let transfer m instr =
      match instr with
      | Store { src; dst } -> (store m src dst, instr)
      | FunCall { dst; _ } -> (invalidate_memory (kill m dst), instr)
      | Copy { dst; _ } -> (define m dst, instr)
      | ( Unary _ | Binary _ | AddPtr _ | AddrOf _ | Load _ | SignExtend _
        | ZeroExtend _ | Truncate _ ) as i -> (
          match dst_of_instr i with
          | Some (Var d) -> (
              let out = define m (Var d) in
              let e = expr_of_instr i (type_of_val ctx.symbols (Var d)) in
              match e with
              | Some e -> (
                  match ExprMap.find_opt e m with
                  | Some t
                    when t <> d && type_of_val ctx.symbols (Var t) = type_of_val ctx.symbols (Var d) ->
                      (out, Copy { src = Var t; dst = Var d })
                  | _ when not (is_mutable_var ctx d || depends_on d e) ->
                      (ExprMap.add e d out, i)
                  | _ -> (out, i))
              | None -> (out, i))
          | _ -> (m, i))
      | Return _ | Jump _ | JumpIfZero _ | JumpIfNotZero _ | Label _ -> (m, instr)
      | Phi { dst; _ } -> (define m dst, instr)
    in
    let in_maps = Array.make n ExprMap.empty in
    let out_maps = Array.make n ExprMap.empty in
    let changed = ref true in
    while !changed do
      changed := false;
      for i = 0 to n - 1 do
        let incoming = if i = 0 then ExprMap.empty else meet (List.map (fun p -> out_maps.(p)) preds.(i)) in
        let outgoing, _ = transfer incoming arr.(i) in
        if
          not (ExprMap.equal Stdlib.( = ) incoming in_maps.(i))
          || not (ExprMap.equal Stdlib.( = ) outgoing out_maps.(i))
        then changed := true;
        in_maps.(i) <- incoming;
        out_maps.(i) <- outgoing
      done
    done;
    Array.mapi (fun i instr -> snd (transfer in_maps.(i) instr)) arr
    |> Array.to_list


(* ---- Loop-invariant code motion (LICM) ----
   Hoist computations whose value is identical on every iteration into the
   loop's preheader, so they run once instead of per-iteration. Soundness
   rests on conservative conditions checked per instruction:
   - it is pure (arithmetic / address / conversion / copy), or a load when
     the loop contains no store or call that could alias it;
   - its operands are invariant: constants, variables with no in-loop
     definition (and not writable through a pointer or call), or variables
     whose every in-loop definition is itself hoisted and dominates the use;
   - its block dominates every loop exit, so it runs whenever the loop does;
   - it is the destination's only in-loop definition, the result is not read
     outside the loop, and every in-loop use is dominated by the definition,
     so moving it earlier — even ahead of a zero-iteration loop — cannot
     change any observed value, and never removes a per-iteration reset.
   Loops are processed innermost-first; a missing preheader is created. *)

let licm_val_vars = function Var x -> [ x ] | Constant _ -> []

let licm_reads = function
  | Return o -> Option.fold ~none:[] ~some:licm_val_vars o
  | Unary { src; _ } | Copy { src; _ } | SignExtend { src; _ }
  | ZeroExtend { src; _ } | Truncate { src; _ } | Load { src; _ } ->
      licm_val_vars src
  | Binary { src1; src2; _ } -> licm_val_vars src1 @ licm_val_vars src2
  | AddrOf { src; _ } -> [ src ]
  | Store { src; dst } -> licm_val_vars src @ licm_val_vars dst
  | AddPtr { ptr; index; _ } -> licm_val_vars ptr @ licm_val_vars index
  | FunCall { f; args; _ } -> licm_val_vars f @ List.concat_map licm_val_vars args
  | JumpIfZero (x, _) | JumpIfNotZero (x, _) -> licm_val_vars x
  | Jump _ | Label _ -> []
  | Phi { sources; _ } -> List.concat_map (fun (_, v) -> licm_val_vars v) sources

let licm_operands = function
  | Copy { src; _ } | Unary { src; _ } | SignExtend { src; _ }
  | ZeroExtend { src; _ } | Truncate { src; _ } | Load { src; _ } ->
      [ src ]
  | Binary { src1; src2; _ } -> [ src1; src2 ]
  | AddPtr { ptr; index; _ } -> [ ptr; index ]
  | _ -> []

let licm_pure_kind = function
  | Copy _ | Unary _ | Binary _ | AddPtr _ | AddrOf _ | SignExtend _
  | ZeroExtend _ | Truncate _ ->
      true
  | _ -> false

let licm_is_terminator = function
  | Jump _ | JumpIfZero _ | JumpIfNotZero _ | Return _ -> true
  | _ -> false

(* Insert [hoisted] before instruction [ins_idx], dropping the instructions
   marked in [hoistable] from their original positions. *)
let licm_insert arr hoistable hoisted ins_idx =
  let n = Array.length arr in
  let out = ref [] in
  for i = 0 to n - 1 do
    if i = ins_idx then out := List.rev_append hoisted !out;
    if not hoistable.(i) then out := arr.(i) :: !out
  done;
  if ins_idx >= n then out := List.rev_append hoisted !out;
  List.rev !out

(* Give a labelled header a dedicated preheader: a new block
   [Label lp; Jump hl] before the header, with every outside predecessor
   retargeted to it. Returns the rewritten body, or None when not possible. *)
let licm_make_preheader (ctx : Context.t) (cfg : Cfg.t) (l : Cfg.loop) =
  let header = l.header in
    match cfg.blocks.(header).label with
    | None -> None
    | Some hl ->
        let lp = Unique_ids.make_label ctx.ids "licm_pre" in
        let loop_set = IntSet.of_list l.blocks in
        let outside_preds =
          IntSet.of_list
            (List.filter
               (fun p -> not (IntSet.mem p loop_set))
               cfg.blocks.(header).preds)
        in
        let arr = cfg.instrs in
        let out = ref [] in
        Array.iter
          (fun (b : Cfg.block) ->
            if b.id = header then begin
              out := Label lp :: !out;
              out := Jump hl :: !out
            end;
            let redirect = IntSet.mem b.id outside_preds in
            for i = b.start to b.start + b.len - 1 do
              let instr =
                if redirect then
                  match arr.(i) with
                  | Jump l' when l' = hl -> Jump lp
                  | JumpIfZero (v, l') when l' = hl -> JumpIfZero (v, lp)
                  | JumpIfNotZero (v, l') when l' = hl -> JumpIfNotZero (v, lp)
                  | x -> x
                else arr.(i)
              in
              out := instr :: !out
            done;
            if redirect && b.id + 1 = header
               && not (licm_is_terminator arr.(b.start + b.len - 1))
            then out := Jump lp :: !out)
          cfg.blocks;
        Some (List.rev !out)

(* Try to hoist from one loop. Returns a rewritten body when a preheader was
   created or invariant instructions were moved, else None. *)
let licm_hoist_loop (ctx : Context.t) (cfg : Cfg.t) block_of (l : Cfg.loop) =
  let arr = cfg.instrs in
  let n = Array.length arr in
  let loop_set = IntSet.of_list l.blocks in
      let loop_indices =
        List.filter (fun i -> IntSet.mem block_of.(i) loop_set) (List.init n Fun.id)
      in
      let exits =
        List.filter
          (fun b ->
            List.exists (fun s -> not (IntSet.mem s loop_set)) cfg.blocks.(b).succs)
          l.blocks
      in
      let dominates_exits b = List.for_all (Cfg.dominates cfg b) exits in
      let has_mem_write =
        List.exists
          (fun i -> match arr.(i) with Store _ | FunCall _ -> true | _ -> false)
          loop_indices
      in
      let outside_reads =
        List.fold_left
          (fun acc i ->
            if IntSet.mem block_of.(i) loop_set then acc
            else List.fold_left (fun s x -> StringSet.add x s) acc (licm_reads arr.(i)))
          StringSet.empty (List.init n Fun.id)
      in
      let defs_of = Hashtbl.create 16 in
      let uses_of = Hashtbl.create 16 in
      let add tbl k v =
        Hashtbl.replace tbl k (v :: (try Hashtbl.find tbl k with Not_found -> []))
      in
      List.iter
        (fun i ->
          (match dst_of_instr arr.(i) with
          | Some (Var d) -> add defs_of d i
          | _ -> ());
          List.iter (fun x -> add uses_of x i) (licm_reads arr.(i)))
        loop_indices;
      let def_dominates d i =
        let bd = block_of.(d) and bi = block_of.(i) in
        if bd = bi then d < i else Cfg.dominates cfg bd bi
      in
      let hoistable = Array.make n false in
      let changed = ref true in
      while !changed do
        changed := false;
        List.iter
          (fun i ->
            let kind_ok =
              licm_pure_kind arr.(i)
              || (match arr.(i) with Load _ -> not has_mem_write | _ -> false)
            in
            if (not hoistable.(i)) && kind_ok && dominates_exits block_of.(i) then begin
              let operands_ok =
                List.for_all
                  (function
                    | Constant _ -> true
                    | Var s -> (
                        match Hashtbl.find_opt defs_of s with
                        | None -> not (has_mem_write && is_mutable_var ctx s)
                        | Some ds ->
                            List.for_all
                              (fun d -> hoistable.(d) && def_dominates d i)
                              ds))
                  (licm_operands arr.(i))
              in
              let dst_ok =
                match dst_of_instr arr.(i) with
                | Some (Var x) ->
                    (* the destination must have exactly one in-loop
                       definition: hoisting a reset (e.g. an inner loop's
                       induction-variable init) out of an outer loop would
                       stop it running once per outer iteration *)
                    (match Hashtbl.find_opt defs_of x with
                    | Some [ _ ] -> true
                    | _ -> false)
                    && not (StringSet.mem x outside_reads)
                    && List.for_all (def_dominates i)
                         (try Hashtbl.find uses_of x with Not_found -> [])
                | _ -> true
              in
              if operands_ok && dst_ok then begin
                hoistable.(i) <- true;
                changed := true
              end
            end)
          loop_indices
      done;
      let hoisted =
        List.filter (fun i -> hoistable.(i)) loop_indices
        |> List.map (fun i -> arr.(i))
      in
      if hoisted = [] then None
      else
        match l.preheader with
        | None -> licm_make_preheader ctx cfg l
        | Some pre ->
            let pb = cfg.blocks.(pre) in
            let last_idx = pb.start + pb.len - 1 in
            let ins_idx =
              if licm_is_terminator arr.(last_idx) then last_idx else last_idx + 1
            in
            Some (licm_insert arr hoistable hoisted ins_idx)

let hoist_loop_invariants (ctx : Context.t) body =
  let rec go body =
    let cfg = Cfg.build body in
    let n = Array.length cfg.instrs in
    if n = 0 then body
    else
      let block_of = Array.make n 0 in
      Array.iter
        (fun (b : Cfg.block) ->
          for i = b.start to b.start + b.len - 1 do
            block_of.(i) <- b.id
          done)
        cfg.blocks;
      let inner_first =
        Array.to_list cfg.loops
        |> List.sort (fun (a : Cfg.loop) (b : Cfg.loop) ->
               compare cfg.depth.(b.header) cfg.depth.(a.header))
      in
      let result = ref None in
      List.iter
        (fun (l : Cfg.loop) ->
          if !result = None then
            match licm_hoist_loop ctx cfg block_of l with
            | Some body' -> result := Some body'
            | None -> ())
        inner_first;
      match !result with Some body' -> go body' | None -> body
  in
  go body

(* ---- Induction-variable strength reduction ----
   For a basic induction variable i (one in-loop definition, i = i + step with
   a constant step) and an address a[i] computed as AddPtr(base, i, scale) with
   a loop-invariant base, replace the per-iteration multiply with a pointer
   that advances by step*scale once per iteration:
     preheader:  p = base            (base materialized if it is an AddrOf)
     loop:       a[i]  ->  copy p
     latch:      p = p + step*scale
   The increment sits in the single back-edge block, after every use, so p
   tracks base + i*scale on every iteration. Conservative requirements: one
   back edge, the update dominates every in-loop use of i, and the base is
   invariant. Nested / multi-latch / multi-definition cases are left alone. *)

let iv_update instr =
  match instr with
  | Binary { op = Add; src1 = Var i; src2 = Constant (step, _); dst = Var d }
    when i = d ->
      Some (i, step)
  | Binary { op = Subtract; src1 = Var i; src2 = Constant (step, _); dst = Var d }
    when i = d ->
      Some (i, Int64.neg step)
  | _ -> None

let iv_reduce_loop (ctx : Context.t) (cfg : Cfg.t) block_of (l : Cfg.loop) =
  let arr = cfg.instrs in
  let n = Array.length arr in
  let loop_set = IntSet.of_list l.blocks in
  let loop_indices =
    List.filter (fun i -> IntSet.mem block_of.(i) loop_set) (List.init n Fun.id)
  in
  (* exactly one back edge gives a single latch where the pointer advances *)
  match l.back_edges with
  | [ (latch, _) ] -> (
      let has_mem_write =
        List.exists
          (fun i -> match arr.(i) with Store _ | FunCall _ -> true | _ -> false)
          loop_indices
      in
      let defs_of = Hashtbl.create 8 in
      let add tbl k v =
        Hashtbl.replace tbl k (v :: (try Hashtbl.find tbl k with Not_found -> []))
      in
      List.iter
        (fun i ->
          match dst_of_instr arr.(i) with
          | Some (Var d) -> add defs_of d i
          | _ -> ())
        loop_indices;
      (* a basic IV: single in-loop definition, an add/sub of a constant, and
         the update sits in the latch so it runs once per iteration after the
         body's uses; the derived pointer advances there too *)
      let single_def v =
        match Hashtbl.find_opt defs_of v with Some [ _ ] -> true | _ -> false
      in
      let iv =
        (* direct form: i = i + constant *)
        match
          List.find_map
            (fun i ->
              match iv_update arr.(i) with
              | Some (v, step) when single_def v && block_of.(i) = latch ->
                  Some (i, v, step)
              | _ -> None)
            loop_indices
        with
        | Some r -> Some r
        | None ->
            (* split form emitted for i++: t = i + constant; i = t *)
            List.find_map
              (fun i ->
                match arr.(i) with
                | Copy { src = Var t; dst = Var v }
                  when block_of.(i) = latch && single_def v -> (
                    match Hashtbl.find_opt defs_of t with
                    | Some [ d ] -> (
                        match arr.(d) with
                        | Binary
                            { op = Add; src1 = Var s; src2 = Constant (step, _);
                              dst = Var t2 }
                          when s = v && t2 = t ->
                            Some (i, v, step)
                        | Binary
                            { op = Subtract; src1 = Var s; src2 = Constant (step, _);
                              dst = Var t2 }
                          when s = v && t2 = t ->
                            Some (i, v, Int64.neg step)
                        | _ -> None)
                    | _ -> None)
                | _ -> None)
              loop_indices
      in
      match iv with
      | None -> None
      | Some (_upd, iv_var, step) -> (
          let base_invariant = function
            | Var b -> (
                match Hashtbl.find_opt defs_of b with
                | None -> not (has_mem_write && is_mutable_var ctx b)
                | Some [ d ] -> (
                    match arr.(d) with AddrOf _ -> true | _ -> false)
                | _ -> false)
            | Constant _ -> false
          in
          let index_tracks i = function
            | Var idx ->
                idx = iv_var
                || List.exists
                     (fun d ->
                       d <> i
                       && (let bd = block_of.(d) and bi = block_of.(i) in
                           if bd = bi then d < i else Cfg.dominates cfg bd bi)
                       &&
                       match arr.(d) with
                       | SignExtend { src = Var s; _ }
                       | ZeroExtend { src = Var s; _ }
                       | Truncate { src = Var s; _ }
                       | Copy { src = Var s; _ } ->
                           s = iv_var
                       | _ -> false)
                     (try Hashtbl.find defs_of idx with Not_found -> [])
            | Constant _ -> false
          in
          let candidates =
            List.filter
              (fun i ->
                match arr.(i) with
                | AddPtr { ptr; index; scale = _; dst = Var _ } ->
                    index_tracks i index && base_invariant ptr
                    && (block_of.(i) <> latch || i < _upd)
                | _ -> false)
              loop_indices
          in
          match candidates with
          | [] -> None
          | _ -> (
              match l.preheader with
              | None -> licm_make_preheader ctx cfg l
              | Some pre ->
                  (* one derived pointer per distinct (base, scale) *)
                  let groups = Hashtbl.create 4 in
                  List.iter
                    (fun i ->
                      match arr.(i) with
                      | AddPtr { ptr; index; scale; dst } ->
                          let key = (ptr, scale) in
                          if not (Hashtbl.mem groups key) then
                            Hashtbl.replace groups key (index, dst)
                      | _ -> ())
                    candidates;
                  let replace = Hashtbl.create 4 in
                  let inits = ref [] in
                  let incrs = ref [] in
                  Hashtbl.iter
                    (fun (base, scale) (index, dst) ->
                      let pt = type_of_val ctx.symbols dst in
                      let p = make_temp ctx pt in
                      let stride = Int64.mul (Int64.of_int scale) step in
                      (* materialize the base address outside the loop *)
                      let base_instrs, base_val =
                        match base with
                        | Var b -> (
                            match Hashtbl.find_opt defs_of b with
                            | None -> ([], Var b)
                            | Some [ d ] -> (
                                match arr.(d) with
                                | AddrOf { src; _ } ->
                                    let a = make_temp ctx pt in
                                    ([ AddrOf { src; dst = Var a } ], Var a)
                                | _ -> ([], Var b))
                            | _ -> ([], Var b))
                        | Constant _ -> ([], base)
                      in
                      (* replicate the index computation at loop entry, where i
                         holds its initial value, so p = base + i0*scale even
                         when the induction variable does not start at zero *)
                      let idx_instrs, idx_val =
                        match index with
                        | Var idx when idx = iv_var -> ([], Var iv_var)
                        | Var idx -> (
                            let kind =
                              List.find_map
                                (fun d ->
                                  match arr.(d) with
                                  | SignExtend { src = Var s; _ } when s = iv_var -> Some `Sign
                                  | ZeroExtend { src = Var s; _ } when s = iv_var -> Some `Zero
                                  | Truncate { src = Var s; _ } when s = iv_var -> Some `Trunc
                                  | Copy { src = Var s; _ } when s = iv_var -> Some `Copy
                                  | _ -> None)
                                (try Hashtbl.find defs_of idx with Not_found -> [])
                            in
                            match kind with
                            | Some k ->
                                let t = make_temp ctx (type_of_val ctx.symbols (Var idx)) in
                                let ins =
                                  match k with
                                  | `Sign -> SignExtend { src = Var iv_var; dst = Var t }
                                  | `Zero -> ZeroExtend { src = Var iv_var; dst = Var t }
                                  | `Trunc -> Truncate { src = Var iv_var; dst = Var t }
                                  | `Copy -> Copy { src = Var iv_var; dst = Var t }
                                in
                                ([ ins ], Var t)
                            | None -> ([], Var iv_var))
                        | Constant _ -> ([], index)
                      in
                      let init =
                        base_instrs @ idx_instrs
                        @ [ AddPtr { ptr = base_val; index = idx_val; scale; dst = Var p } ]
                      in
                      inits := !inits @ init;
                      incrs :=
                        !incrs
                        @ [ Binary
                              { op = Add; src1 = Var p;
                                src2 = Constant (stride, pt); dst = Var p } ];
                      List.iter
                        (fun i ->
                          match arr.(i) with
                          | AddPtr { ptr; scale = s; dst = d }
                            when ptr = base && s = scale ->
                              Hashtbl.replace replace i (Copy { src = Var p; dst = d })
                          | _ -> ())
                        candidates)
                    groups;
                  if Hashtbl.length replace = 0 then None
                  else
                    let pb = cfg.blocks.(pre) in
                    let pre_last = pb.start + pb.len - 1 in
                    let pre_ins =
                      if licm_is_terminator arr.(pre_last) then pre_last
                      else pre_last + 1
                    in
                    let lb = cfg.blocks.(latch) in
                    let latch_ins = lb.start + lb.len - 1 in
                    let inits = !inits and incrs = !incrs in
                    let out = ref [] in
                    for i = 0 to n - 1 do
                      if i = pre_ins then out := List.rev_append inits !out;
                      if i = latch_ins then out := List.rev_append incrs !out;
                      let instr =
                        match Hashtbl.find_opt replace i with
                        | Some r -> r
                        | None -> arr.(i)
                      in
                      out := instr :: !out
                    done;
                    if pre_ins >= n then out := List.rev_append inits !out;
                    if latch_ins >= n then out := List.rev_append incrs !out;
                    Some (List.rev !out))))
  | _ -> None

let reduce_induction_variables (ctx : Context.t) body =
  let rec go body =
    let cfg = Cfg.build body in
    let n = Array.length cfg.instrs in
    if n = 0 then body
    else
      let block_of = Array.make n 0 in
      Array.iter
        (fun (b : Cfg.block) ->
          for i = b.start to b.start + b.len - 1 do
            block_of.(i) <- b.id
          done)
        cfg.blocks;
      let inner_first =
        Array.to_list cfg.loops
        |> List.sort (fun (a : Cfg.loop) (b : Cfg.loop) ->
               compare cfg.depth.(b.header) cfg.depth.(a.header))
      in
      let result = ref None in
      List.iter
        (fun (l : Cfg.loop) ->
          if !result = None then
            match iv_reduce_loop ctx cfg block_of l with
            | Some body' -> result := Some body'
            | None -> ())
        inner_first;
      match !result with Some body' -> go body' | None -> body
  in
  go body

(* ---- Fixed-point driver ---- *)

(* ---- Function inlining ----
   Small direct calls are expanded in place: arguments copy into renamed
   parameters, returns become copies to a result temporary plus a jump to a
   continuation label. Aggregates are copied chunk by chunk. Recursive calls
   are expanded only to a bounded depth; a global budget caps code growth. *)

let chunk_sizes size =
  let rec go n acc =
    if n >= 8 then go (n - 8) ((8, Types.Long) :: acc)
    else if n >= 4 then go (n - 4) ((4, Types.Int) :: acc)
    else if n >= 2 then go (n - 2) ((2, Types.Short) :: acc)
    else if n >= 1 then go (n - 1) ((1, Types.Char) :: acc)
    else List.rev acc
  in
  go size []

let copy_aggregate (ctx : Context.t) src_addr dst_addr size =
  let offset = ref 0 in
  List.concat_map
    (fun (chunk, chunk_t) ->
      let off = Constant (Int64.of_int !offset, Types.Long) in
      let sp = make_temp ctx (Types.Pointer chunk_t) in
      let dp = make_temp ctx (Types.Pointer chunk_t) in
      let tmp = make_temp ctx chunk_t in
      offset := !offset + chunk;
      [
        AddPtr { ptr = src_addr; index = off; scale = 1; dst = Var sp };
        AddPtr { ptr = dst_addr; index = off; scale = 1; dst = Var dp };
        Load { src = Var sp; dst = Var tmp };
        Store { src = Var tmp; dst = Var dp };
      ])
    (chunk_sizes size)

let addr_of_val (ctx : Context.t) v t =
  match v with
  | Var x ->
      let a = make_temp ctx (Types.Pointer t) in
      ([ AddrOf { src = x; dst = Var a } ], Var a)
  | Constant _ -> failwith "Internal error: aggregate constant place"

(* ---- Scalar replacement of aggregates ----
   A non-escaping local aggregate accessed only at constant offsets is
   promoted to scalar member pseudos. tacky_gen lowers every aggregate
   read/write (member access, whole-struct copy, by-value argument copy) to
   chunk Load/Store through AddrOf, so rewriting those into member Copies
   scalarizes the object; copies between two promoted objects become
   member-wise copies that propagation and CSE then clean up. *)

let scalar_leaves (ctx : Context.t) t =
  let rec go t off prefix =
    match t with
    | Types.Structure tag ->
        let def = Types.get_struct ctx.types tag in
        List.concat_map
          (fun m ->
            go m.Types.member_type
              (off + m.Types.member_offset)
              (prefix ^ "." ^ m.Types.member_name))
          def.Types.members
    | Types.Array (elem, n) ->
        let es = Types.size ctx.types elem in
        List.concat_map
          (fun i -> go elem (off + (i * es)) (prefix ^ "[" ^ string_of_int i ^ "]"))
          (List.init n (fun i -> i))
    | _ -> [ (off, prefix, t) ]
  in
  go t 0 ""

let sra_def_var instr =
  match instr with
  | Unary { dst; _ } | Binary { dst; _ } | Copy { dst; _ }
  | SignExtend { dst; _ } | ZeroExtend { dst; _ } | Truncate { dst; _ }
  | AddrOf { dst; _ } | Load { dst; _ } | AddPtr { dst; _ } | FunCall { dst; _ } ->
      (match dst with Var d -> Some d | _ -> None)
  | _ -> None

let scalar_replace_aggregates (ctx : Context.t) body params =
  let arr = Array.of_list body in
  let param_set = StringSet.of_list params in
  let def_count = Hashtbl.create 32 in
  Array.iter
    (fun ins ->
      match sra_def_var ins with
      | Some d ->
          Hashtbl.replace def_count d
            (1 + try Hashtbl.find def_count d with Not_found -> 0)
      | None -> ())
    arr;
  (* candidate aggregates: local, non-parameter, address taken *)
  let candidates =
    Array.fold_left
      (fun acc ins ->
        match ins with
        | AddrOf { src; _ }
          when (not (StringSet.mem src param_set))
               && (not (StringSet.mem src acc))
               &&
               match Symbols.get_opt ctx.symbols src with
               | Some { attrs = Symbols.LocalAttr; t } -> Types.is_aggregate t
               | _ -> false ->
            StringSet.add src acc
        | _ -> acc)
      StringSet.empty arr
  in
  let replace_map = ref StringMap.empty in (* deriv temp -> member pseudo *)
  let drop = ref IntSet.empty in
  let member_of = Hashtbl.create 32 in (* (V, offset) -> pseudo *)
  StringSet.iter
    (fun v ->
      let vt = (Symbols.get ctx.symbols v).t in
      let leaves = scalar_leaves ctx vt in
      let leaf_at off =
        List.find_opt (fun (o, _, _) -> o = off) leaves
      in
      let deriv = Hashtbl.create 8 in
      let valid = ref true in
      let invalidate _ = valid := false in
      let single_def d = Hashtbl.find_opt def_count d = Some 1 in
      (* build derivative temps *)
      let changed = ref true in
      while !changed do
        changed := false;
        Array.iter
          (fun ins ->
            let add d off =
              if not (single_def d) then invalidate ("multidef " ^ d)
              else if Hashtbl.find_opt deriv d <> Some off then begin
                Hashtbl.replace deriv d off;
                changed := true
              end
            in
            match ins with
            | AddrOf { src; dst = Var d } when src = v -> add d 0
            | AddPtr { ptr = Var p; index = Constant (off, _); scale; dst = Var d }
              when Hashtbl.mem deriv p ->
                add d (Hashtbl.find deriv p + (Int64.to_int off * scale))
            | AddPtr { ptr = Var p; dst = Var _; _ } when Hashtbl.mem deriv p ->
                invalidate "varindex-build"
            | Copy { src = Var s; dst = Var d } when Hashtbl.mem deriv s ->
                add d (Hashtbl.find deriv s)
            | _ -> ())
          arr
      done;
      let is_deriv = function Var x -> Hashtbl.mem deriv x | _ -> false in
      let accesses = ref [] in
      let vdrop = ref IntSet.empty in
      Array.iteri
        (fun idx ins ->
          match ins with
          | Load { src; dst } when is_deriv src ->
              let off = Hashtbl.find deriv (match src with Var x -> x | _ -> "") in
              accesses := (off, Types.size ctx.types (type_of_val ctx.symbols dst)) :: !accesses;
              vdrop := IntSet.add idx !vdrop
          | Store { src; dst } when is_deriv dst ->
              if is_deriv src then invalidate "store-deriv-src";
              let off = Hashtbl.find deriv (match dst with Var x -> x | _ -> "") in
              accesses := (off, Types.size ctx.types (type_of_val ctx.symbols src)) :: !accesses;
              vdrop := IntSet.add idx !vdrop
          | AddPtr { ptr; index; dst; _ } when is_deriv ptr && is_deriv dst ->
              if not (match index with Constant _ -> true | _ -> false) then
                invalidate "varindex";
              vdrop := IntSet.add idx !vdrop
          | Copy { src; dst } when is_deriv src && is_deriv dst ->
              vdrop := IntSet.add idx !vdrop
          | AddrOf { src; dst } when src = v && is_deriv dst ->
              vdrop := IntSet.add idx !vdrop
          | FunCall { f; args; dst } ->
              (* a call's aggregate result is materialized by codegen, not by
                 TACKY stores, so such an object must stay in memory *)
              if is_deriv f || List.exists is_deriv args || is_deriv dst then
                invalidate "call-deriv";
              if (match f with Var x -> x = v | _ -> false)
                 || List.exists (function Var x -> x = v | _ -> false) args
                 || (match dst with Var x -> x = v | _ -> false)
              then invalidate "call-v"
          | Return o ->
              if Option.fold ~none:false ~some:is_deriv o then invalidate "ret-deriv";
              if Option.fold ~none:false ~some:(function Var x -> x = v | _ -> false) o
              then invalidate "ret-v"
          | Store { src; _ } when is_deriv src -> invalidate "stored-addr"
          | JumpIfZero (x, _) | JumpIfNotZero (x, _) -> if is_deriv x then invalidate "jump"
          | Unary { src; _ } | SignExtend { src; _ } | ZeroExtend { src; _ }
          | Truncate { src; _ } ->
              if is_deriv src then invalidate "unary"
          | Binary { src1; src2; _ } ->
              if is_deriv src1 || is_deriv src2 then invalidate "binary"
          | _ -> ())
        arr;
      (* every accessed offset must be a scalar leaf of matching size *)
      List.iter
        (fun (off, sz) ->
          match leaf_at off with
          | Some (_, _, lt) when Types.size ctx.types lt = sz -> ()
          | _ -> valid := false)
        !accesses;
      if !valid && !accesses <> [] then begin
        drop := IntSet.union !drop !vdrop;
        (* create member pseudos and record rewrites *)
        let member off =
          match Hashtbl.find_opt member_of (v, off) with
          | Some p -> p
          | None ->
              let _, _, lt =
                match leaf_at off with
                | Some l -> l
                | None -> failwith "Internal error: sra leaf"
              in
              let p = v ^ ".sra" ^ string_of_int off in
              Symbols.add_automatic_var ctx.symbols p ~t:lt;
              Hashtbl.replace member_of (v, off) p;
              p
        in
        Hashtbl.iter
          (fun d off -> replace_map := StringMap.add d (member off) !replace_map)
          deriv
      end)
    candidates;
  if StringMap.is_empty !replace_map then body
  else
    let out = ref [] in
    Array.iteri
      (fun idx ins ->
        if IntSet.mem idx !drop then
          match ins with
          | Load { src = Var s; dst } ->
              let m = StringMap.find s !replace_map in
              out := Copy { src = Var m; dst } :: !out
          | Store { src; dst = Var s } ->
              let m = StringMap.find s !replace_map in
              out := Copy { src; dst = Var m } :: !out
          | _ -> () (* dropped AddrOf/AddPtr/Copy address chains *)
        else out := ins :: !out)
      arr;
    List.rev !out

let inline_functions (ctx : Context.t) top_levels =
  let functions =
    List.fold_left
      (fun acc tl ->
        match tl with
        | Function { name; params; body; _ } -> StringMap.add name (params, body) acc
        | _ -> acc)
      StringMap.empty top_levels
  in
  (* Call graph + transitive closure: a function that can reach itself is
     recursive. Inlining a recursive callee never removes the call (the
     recursion remains) yet multiplies its body across the expansion tree —
     pure code growth, so skip it. *)
  let callees =
    StringMap.map
      (fun (_, body) ->
        List.fold_left
          (fun acc ins ->
            match ins with
            | FunCall { f = Var n; _ } when StringMap.mem n functions ->
                StringSet.add n acc
            | _ -> acc)
          StringSet.empty body)
      functions
  in
  let reach = Hashtbl.create 16 in
  StringMap.iter (fun n cs -> Hashtbl.replace reach n cs) callees;
  let changed = ref true in
  while !changed do
    changed := false;
    StringMap.iter
      (fun n _ ->
        let cs = Hashtbl.find reach n in
        let expanded =
          StringSet.fold
            (fun c acc ->
              StringSet.union acc
                (try Hashtbl.find reach c with Not_found -> StringSet.empty))
            cs cs
        in
        if not (StringSet.equal expanded cs) then begin
          Hashtbl.replace reach n expanded;
          changed := true
        end)
      functions
  done;
  let is_recursive name =
    try StringSet.mem name (Hashtbl.find reach name) with Not_found -> false
  in
  let inlineable name =
    match StringMap.find_opt name functions with
    | Some (_, body) -> not (is_recursive name) && List.length body <= 50
    | None -> false
  in
  let budget = ref 200 in
  let rec process body depth =
    List.concat_map
      (fun instr ->
        match instr with
        | FunCall { f = Var name; args; dst }
          when depth > 0 && !budget > 0 && inlineable name ->
            decr budget;
            expand name args dst (depth - 1)
        | _ -> [ instr ])
      body
  and expand name args dst depth =
    let params, body = StringMap.find name functions in
    let ret_t =
      match (Symbols.get ctx.symbols name).t with
      | Types.FunType { ret_type; _ } -> ret_type
      | _ -> Types.Void
    in
    (* rename callee locals (params and automatics); statics and function
       symbols keep their names *)
    let rmap = ref StringMap.empty in
    let rename_var x =
      match Symbols.get_opt ctx.symbols x with
      | Some { attrs = Symbols.LocalAttr; t } -> (
          match StringMap.find_opt x !rmap with
          | Some n -> n
          | None ->
              let n = make_temp ctx t in
              (* The clone must stay memory-backed like the original: its
                 address may be taken and stored through in the inlined body. *)
              if Symbols.is_address_taken ctx.symbols x then Symbols.mark_address_taken ctx.symbols n;
              rmap := StringMap.add x n !rmap;
              n)
      | _ -> x
    in
    let rv v = match v with Var x -> Var (rename_var x) | Constant _ -> v in
    let lmap = ref StringMap.empty in
    let rename_label l =
      match StringMap.find_opt l !lmap with
      | Some n -> n
      | None ->
          let n = Unique_ids.make_label ctx.ids "inline" in
          lmap := StringMap.add l n !lmap;
          n
    in
    let rename_instr instr =
      match instr with
      | Return v -> Return (Option.map rv v)
      | Unary { op; src; dst } -> Unary { op; src = rv src; dst = rv dst }
      | Binary { op; src1; src2; dst } ->
          Binary { op; src1 = rv src1; src2 = rv src2; dst = rv dst }
      | Copy { src; dst } -> Copy { src = rv src; dst = rv dst }
      | SignExtend { src; dst } -> SignExtend { src = rv src; dst = rv dst }
      | ZeroExtend { src; dst } -> ZeroExtend { src = rv src; dst = rv dst }
      | Truncate { src; dst } -> Truncate { src = rv src; dst = rv dst }
      | AddrOf { src; dst } -> AddrOf { src = rename_var src; dst = rv dst }
      | Load { src; dst } -> Load { src = rv src; dst = rv dst }
      | Store { src; dst } -> Store { src = rv src; dst = rv dst }
      | AddPtr { ptr; index; scale; dst } ->
          AddPtr { ptr = rv ptr; index = rv index; scale; dst = rv dst }
      | Jump l -> Jump (rename_label l)
      | JumpIfZero (v, l) -> JumpIfZero (rv v, rename_label l)
      | JumpIfNotZero (v, l) -> JumpIfNotZero (rv v, rename_label l)
      | Label l -> Label (rename_label l)
      | FunCall { f; args; dst } ->
          FunCall { f = rv f; args = List.map rv args; dst = rv dst }
      | Phi { dst; sources } ->
          Phi { dst = rv dst; sources = List.map (fun (l, v) -> (rename_label l, rv v)) sources }
    in
    let cont = Unique_ids.make_label ctx.ids "inline_cont" in
    let result_tmp =
      if ret_t = Types.Void then None else Some (make_temp ctx ret_t)
    in
    let arg_copies =
      List.concat
        (List.map2
           (fun p a ->
             let pt = (Symbols.get ctx.symbols p).t in
             let p' = Var (rename_var p) in
             if Types.is_aggregate pt then
               let si, sa = addr_of_val ctx a pt in
               let di, da = addr_of_val ctx p' pt in
               si @ di @ copy_aggregate ctx sa da (Types.size ctx.types pt)
             else [ Copy { src = a; dst = p' } ])
           params args)
    in
    let body = List.map rename_instr body in
    let body = process body depth in
    let rewrite_return instr =
      match instr with
      | Return None -> [ Jump cont ]
      | Return (Some v) -> (
          match result_tmp with
          | None -> [ Jump cont ]
          | Some rt when Types.is_aggregate ret_t ->
              let si, sa = addr_of_val ctx v ret_t in
              let di, da = addr_of_val ctx (Var rt) ret_t in
              si @ di @ copy_aggregate ctx sa da (Types.size ctx.types ret_t) @ [ Jump cont ]
          | Some rt -> [ Copy { src = v; dst = Var rt }; Jump cont ])
      | i -> [ i ]
    in
    let body_instrs = List.concat_map rewrite_return body in
    let result_copy =
      match result_tmp with
      | None -> []
      | Some rt when Types.is_aggregate ret_t ->
          let si, sa = addr_of_val ctx (Var rt) ret_t in
          let di, da = addr_of_val ctx dst ret_t in
          si @ di @ copy_aggregate ctx sa da (Types.size ctx.types ret_t)
      | Some rt -> [ Copy { src = Var rt; dst } ]
    in
    arg_copies @ body_instrs @ [ Label cont ] @ result_copy
  in
  List.map
    (function
      | Function f -> Function { f with body = process f.body 3 }
      | StaticVariable _ as sv -> sv)
    top_levels

let optimize_body (ctx : Context.t) body =
  let rec loop body =
    let body' =
      body
      |> fold_constants ctx
      |> simplify_algebra ctx
      |> propagate_copies ctx
      |> eliminate_redundant ctx
      |> rotate_loops ctx
      |> hoist_loop_invariants ctx
      |> reduce_induction_variables ctx
      |> thread_jumps ctx
      |> eliminate_unreachable ctx
      |> eliminate_dead_stores ctx
    in
    if body' = body then body else loop body'
  in
  loop body

let optimize_program (ctx : Context.t) (Program top_levels) =
  let top_levels = inline_functions ctx top_levels in
  Program
    (List.map
       (function
         | Function f ->
             let body = scalar_replace_aggregates ctx f.body f.params in
             Function { f with body = optimize_body ctx body }
         | StaticVariable _ as sv -> sv)
       top_levels)
