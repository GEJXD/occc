open Tacky

type expression =
  | Unary_expr of unary_operator * tacky_val
  | Binary_expr of binary_operator * tacky_val * tacky_val
  | Sign_extend of tacky_val
  | Zero_extend of tacky_val
  | Truncate_expr of tacky_val

type edge_value = Reuse of tacky_val | Insert of expression

type edge_insertions = {
  results : (Types.t * expression, tacky_val) Hashtbl.t;
  mutable instructions : instruction list;
}

let ( let* ) = Option.bind

let is_scalar = function Types.Pointer _ -> true | t -> Types.is_integer t

let is_unsigned_integer t = Types.is_integer t && Types.is_unsigned t

let binary_expr op a b =
  match op with
  | (Add | Multiply | BitAnd | BitOr | BitXor | Equal | NotEqual) when b < a ->
      Binary_expr (op, b, a)
  | _ -> Binary_expr (op, a, b)

let map_operands f = function
  | Unary_expr (op, src) ->
      let* src = f src in
      Some (Unary_expr (op, src))
  | Binary_expr (op, a, b) ->
      let* a = f a in
      let* b = f b in
      Some (binary_expr op a b)
  | Sign_extend src -> Option.map (fun src -> Sign_extend src) (f src)
  | Zero_extend src -> Option.map (fun src -> Zero_extend src) (f src)
  | Truncate_expr src -> Option.map (fun src -> Truncate_expr src) (f src)

let instruction dst = function
  | Unary_expr (op, src) -> Unary { op; src; dst }
  | Binary_expr (op, src1, src2) -> Binary { op; src1; src2; dst }
  | Sign_extend src -> SignExtend { src; dst }
  | Zero_extend src -> ZeroExtend { src; dst }
  | Truncate_expr src -> Truncate { src; dst }

let destination = function
  | Unary { dst; _ } | Binary { dst; _ } | Copy { dst; _ }
  | SignExtend { dst; _ } | ZeroExtend { dst; _ } | Truncate { dst; _ }
  | AddrOf { dst; _ } | Load { dst; _ } | AddPtr { dst; _ }
  | FunCall { dst; _ } | Phi { dst; _ } -> Some dst
  | Return _ | Store _ | Jump _ | JumpIfZero _ | JumpIfNotZero _ | Label _ -> None

(* Only operations whose execution is safe for every value of their operands
   may move across instructions in the join. For shifts, this requires a
   known in-range count and, for left shift, an unsigned left operand. *)
let expression ctx type_of operand t = function
  | Unary { op; src; _ } ->
      let* src = operand src in
      let total =
        match op with
        | Not -> Types.is_integer t
        | Complement -> Types.is_integer t && Types.is_integer (type_of src)
        | Negate -> Types.is_integer t && type_of src = t
      in
      if total then Some (Unary_expr (op, src)) else None
  | Binary { op = (Divide | Mod); _ } -> None
  | Binary { op; src1; src2; _ } ->
      let* a = operand src1 in
      let* b = operand src2 in
      let ta = type_of a and tb = type_of b in
      let integers = Types.is_integer ta && Types.is_integer tb in
      let total =
        match op with
        | Add | Subtract | Multiply -> Types.is_integer t && ta = t && tb = t
        | BitAnd | BitOr | BitXor -> integers && Types.is_integer t
        | Equal | NotEqual -> Types.is_integer t
        | LessThan | LessOrEqual | GreaterThan | GreaterOrEqual ->
            integers && Types.is_integer t
        | ShiftLeft | ShiftRight -> (
            integers && ta = t && (op = ShiftRight || is_unsigned_integer t)
            &&
            match b with
            | Constant (count, _) ->
                count >= 0L && count < Int64.of_int (8 * Types.size ctx.Context.types t)
            | Var _ -> false)
        | Divide | Mod -> false
      in
      if total then Some (binary_expr op a b) else None
  | SignExtend { src; _ } when Types.is_integer t && Types.is_integer (type_of src) ->
      Option.map (fun src -> Sign_extend src) (operand src)
  | ZeroExtend { src; _ } when Types.is_integer t && Types.is_integer (type_of src) ->
      Option.map (fun src -> Zero_extend src) (operand src)
  | Truncate { src; _ } when Types.is_integer t && Types.is_integer (type_of src) ->
      Option.map (fun src -> Truncate_expr src) (operand src)
  | _ -> None

let optimize (ctx : Context.t) body =
  let cfg = Cfg.build body in
  let is_join (block : Cfg.block) =
    if block.id = cfg.entry then false
    else
      match block.preds with
      | _ :: _ :: _ -> List.for_all (fun p -> cfg.idom.(p) <> -1) block.preds
      | _ -> false
  in
  if not (List.exists (fun b -> is_join cfg.blocks.(b)) cfg.rpo) then body
  else
    let type_of = type_of_val ctx.symbols in
    let stable = function
      | Constant (_, t) -> is_scalar t
      | Var v -> (
          match Symbols.get ctx.symbols v with
          | { attrs = Symbols.LocalAttr; t } ->
              is_scalar t && not (Symbols.is_address_taken ctx.symbols v)
          | _ -> false)
    in
    let label b =
      match cfg.blocks.(b).label with
      | Some l -> l
      | None -> failwith "Internal error: PRE unlabeled block"
    in
    let iter_body f =
      List.iter
        (fun b ->
          let block = cfg.blocks.(b) in
          for i = block.start + 1 to block.start + block.len - 1 do
            f block i cfg.instrs.(i)
          done)
        cfg.rpo
    in
    let definitions = Hashtbl.create 64 in
    let copies = Hashtbl.create 64 in
    iter_body (fun block i ins ->
        match destination ins with
        | Some (Var name as dst) when stable dst ->
            Hashtbl.add definitions name (block.id, i);
            (match ins with
            | Copy { src; _ } when type_of src = type_of dst && stable src ->
                Hashtbl.add copies name src
            | _ -> ())
        | _ -> ());
    let rec canonicalize = function
      | Constant (bits, t) -> Constant (Types.normalize t bits, t)
      | Var v as value -> (
          match Hashtbl.find_opt copies v with
          | None -> value
          | Some src ->
              let value = canonicalize src in
              if value <> src then Hashtbl.replace copies v value;
              value)
    in
    let operand v = if stable v then Some (canonicalize v) else None in
    let occurrences = Hashtbl.create 64 in
    let candidates = ref [] in
    iter_body (fun block i ins ->
        match destination ins with
        | Some (Var _ as dst) when stable dst -> (
            let t = type_of dst in
            match expression ctx type_of operand t ins with
            | Some expr ->
                let latest = Hashtbl.find_opt occurrences (block.id, t, expr) in
                Hashtbl.replace occurrences (block.id, t, expr) dst;
                if latest = None && is_join block then
                  candidates := (block, i, dst, t, expr) :: !candidates
            | None -> ())
        | _ -> ());
    let available_value pred = function
      | Constant _ -> true
      | Var v -> (
          match Hashtbl.find_opt definitions v with
          | Some (block, _) -> Cfg.dominates cfg block pred
          | None -> true (* A live-in scalar, such as an incoming parameter. *))
    in
    let translate join pred value =
      let* value =
        match value with
        | Constant _ -> Some value
        | Var name -> (
            match Hashtbl.find_opt definitions name with
            | Some (block, i) when block = join -> (
                match cfg.instrs.(i) with
                | Phi { sources; _ } ->
                    let* src = List.assoc_opt (label pred) sources in
                    if type_of src = type_of value then operand src else None
                | _ -> None)
            | _ -> Some value)
      in
      (* On a back edge a phi source can be a value from the previous visit
         to the join. Translate the original operand once, even in that case. *)
      if available_value pred value then Some value else None
    in
    let rec find_available b t expr =
      match Hashtbl.find_opt occurrences (b, t, expr) with
      | Some _ as hit -> hit
      | None -> if b = cfg.entry then None else find_available cfg.idom.(b) t expr
    in
    let plan (block : Cfg.block) t expr =
      let rec gather reused missing acc = function
        | [] -> if reused then Some (List.rev acc) else None
        | pred :: rest -> (
            let* on_edge = map_operands (translate block.id pred) expr in
            match find_available pred t on_edge with
            | Some v -> gather true missing ((pred, Reuse v) :: acc) rest
            (* Eliminating one occurrence can add at most one net computation. *)
            | None when missing < 2 ->
                gather reused (missing + 1) ((pred, Insert on_edge) :: acc) rest
            | None -> None)
      in
      gather false 0 [] block.preds
    in
    let removed = Hashtbl.create 16 in
    let phis = Array.make (Array.length cfg.blocks) [] in
    let edges = Hashtbl.create 16 in
    let insertion_order = ref [] in
    let insert pred succ t expr =
      let edge =
        match Hashtbl.find_opt edges (pred, succ) with
        | Some edge -> edge
        | None ->
            let edge = { results = Hashtbl.create 4; instructions = [] } in
            Hashtbl.add edges (pred, succ) edge;
            insertion_order := (pred, succ, edge) :: !insertion_order;
            edge
      in
      match Hashtbl.find_opt edge.results (t, expr) with
      | Some dst -> dst
      | None ->
          let name = Unique_ids.make_temporary ctx.ids in
          Symbols.add_automatic_var ctx.symbols name ~t;
          let dst = Var name in
          Hashtbl.add edge.results (t, expr) dst;
          edge.instructions <- instruction dst expr :: edge.instructions;
          dst
    in
    List.iter
      (fun (block, i, dst, t, expr) ->
        (* A dominating occurrence is ordinary global CSE. *)
        if find_available cfg.idom.(block.Cfg.id) t expr = None then
          match plan block t expr with
          | None -> ()
          | Some incoming ->
              let sources =
                List.map
                  (fun (pred, value) ->
                    let value =
                      match value with
                      | Reuse v -> v
                      | Insert expr -> insert pred block.id t expr
                    in
                    (label pred, value))
                  incoming
              in
              Hashtbl.add removed i ();
              phis.(block.id) <- Phi { dst; sources } :: phis.(block.id))
      (List.rev !candidates);
    if Hashtbl.length removed = 0 then body
    else
      let rewritten =
        Array.fold_right
          (fun (block : Cfg.block) tail ->
            let rest = ref tail in
            for i = block.start + block.len - 1 downto block.start + 1 do
              if not (Hashtbl.mem removed i) then rest := cfg.instrs.(i) :: !rest
            done;
            cfg.instrs.(block.start) :: List.rev_append phis.(block.id) !rest)
          cfg.blocks []
      in
      (* Install the phis first so splitting an edge updates their predecessor
         labels together with all existing phis. Batch insertions on each edge. *)
      List.fold_left
        (fun body (pred, succ, edge) ->
          fst
            (Ssa.insert_on_edge ctx body ~pred:(label pred) ~succ:(label succ)
               (List.rev edge.instructions)))
        rewritten (List.rev !insertion_order)
