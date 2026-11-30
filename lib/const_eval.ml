(* Evaluates integer constant expressions (case labels, static and file-scope
   initializers). Arithmetic follows C semantics at the operands' types:
   integer promotions, usual arithmetic conversions, signed/unsigned
   operations at the type's width. Returns None for expressions that are not
   constant or whose behavior is undefined (division by zero, out-of-range
   shifts). *)

let is_comparison = function
  | Ast.Equal | Ast.NotEqual | Ast.LessThan | Ast.LessOrEqual | Ast.GreaterThan
  | Ast.GreaterOrEqual | Ast.And | Ast.Or ->
      true
  | _ -> false

let is_shift = function Ast.ShiftLeft | Ast.ShiftRight -> true | _ -> false

(* Type of a binary result computed at type [t] (operands already converted;
   for shifts [t] is the promoted left operand's type). Comparisons and
   logical operators yield int. *)
let result_type op t = if is_comparison op then Types.Int else t

let eval_unop op v t =
  match op with
  | Ast.Complement -> Types.normalize t (Int64.lognot v)
  | Ast.Negate -> Types.normalize t (Int64.neg v)
  | Ast.Not -> if v = 0L then 1L else 0L
  | Ast.Plus -> v

(* Operands must already be converted to [t] (for shifts, [t] is the left
   operand's type and [b] is the raw count). *)
let eval_binop tbl op a b t =
  let signed = Types.is_signed t in
  let wrap v = Types.normalize t v in
  let width = 8 * Types.size tbl t in
  let bool x = if x then 1L else 0L in
  let cmp op =
    let c = if signed then Int64.compare a b else Int64.unsigned_compare a b in
    bool (op c 0)
  in
  match op with
  | Ast.Add -> Some (wrap (Int64.add a b))
  | Ast.Subtract -> Some (wrap (Int64.sub a b))
  | Ast.Multiply -> Some (wrap (Int64.mul a b))
  | Ast.Divide ->
      (* leave division by zero and INT_MIN / -1 to trap at runtime,
         exactly as the generated idiv would *)
      if b = 0L || (signed && a = Int64.min_int && b = -1L) then None
      else Some (wrap (if signed then Int64.div a b else Int64.unsigned_div a b))
  | Ast.Mod ->
      if b = 0L || (signed && a = Int64.min_int && b = -1L) then None
      else Some (wrap (if signed then Int64.rem a b else Int64.unsigned_rem a b))
  | Ast.BitAnd -> Some (wrap (Int64.logand a b))
  | Ast.BitOr -> Some (wrap (Int64.logor a b))
  | Ast.BitXor -> Some (wrap (Int64.logxor a b))
  | Ast.ShiftLeft ->
      let n = Int64.to_int b in
      if n < 0 || n >= width then None else Some (wrap (Int64.shift_left a n))
  | Ast.ShiftRight ->
      let n = Int64.to_int b in
      if n < 0 || n >= width then None
      else
        Some
          (wrap
             (if signed then Int64.shift_right a n
              else Int64.shift_right_logical a n))
  | Ast.And -> Some (bool (a <> 0L && b <> 0L))
  | Ast.Or -> Some (bool (a <> 0L || b <> 0L))
  | Ast.Equal -> Some (bool (a = b))
  | Ast.NotEqual -> Some (bool (a <> b))
  | Ast.LessThan -> Some (cmp ( < ))
  | Ast.LessOrEqual -> Some (cmp ( <= ))
  | Ast.GreaterThan -> Some (cmp ( > ))
  | Ast.GreaterOrEqual -> Some (cmp ( >= ))

let rec eval ?(type_of : Ast.exp -> Types.t option = fun _ -> None) tbl (e : Ast.exp) =
  match e.it with
  | Ast.Constant (v, t) -> Some (v, t)
  | Ast.Cast (t, e) ->
      Option.map (fun (v, _) -> (Types.normalize t v, t)) (eval ~type_of tbl e)
  | Ast.SizeOfType t ->
      if Types.is_complete tbl t then
        Some (Int64.of_int (Types.size tbl t), Types.ULong)
      else None
  | Ast.SizeOfExp e ->
      (* [sizeof] does not evaluate its operand. Use the caller's type
         information when available; keep the old constant-only fallback for
         unit tests and already-typed ASTs. *)
      let operand_type =
        match type_of e with
        | Some t -> Some t
        | None -> Option.map snd (eval tbl e)
      in
      (match operand_type with
      | Some t when Types.is_complete tbl t ->
          Some (Int64.of_int (Types.size tbl t), Types.ULong)
      | _ -> None)
  | Ast.AddrOf _ | Ast.Deref _ -> None
  | Ast.Unary (op, e) ->
      Option.map
        (fun (v, t) ->
          let t = Types.promote t in
          (eval_unop op (Types.normalize t v) t,
           if op = Ast.Not then Types.Int else t))
        (eval ~type_of tbl e)
  | Ast.Binary (Ast.And, e1, e2) -> (
      match eval ~type_of tbl e1 with
      | Some (0L, _) -> Some (0L, Types.Int)
      | Some _ -> (
          match eval ~type_of tbl e2 with
          | Some (0L, _) -> Some (0L, Types.Int)
          | Some _ -> Some (1L, Types.Int)
          | None -> None)
      | None -> None)
  | Ast.Binary (Ast.Or, e1, e2) -> (
      match eval ~type_of tbl e1 with
      | Some (0L, _) -> eval ~type_of tbl e2
      | Some _ -> Some (1L, Types.Int)
      | None -> None)
  | Ast.Binary (op, e1, e2) -> (
      match (eval ~type_of tbl e1, eval ~type_of tbl e2) with
      | Some (a, t1), Some (b, t2) ->
          let t =
            if is_shift op then Types.promote t1
            else Types.common_type tbl t1 t2
          in
          let a = Types.normalize t a in
          let b = if is_shift op then b else Types.normalize t b in
          Option.map (fun v -> (v, result_type op t)) (eval_binop tbl op a b t)
      | _ -> None)
  | Ast.Conditional { condition; then_result; else_result } -> (
      match eval ~type_of tbl condition with
      | Some (0L, _) -> eval ~type_of tbl else_result
      | Some _ -> eval ~type_of tbl then_result
      | None -> None)
  | _ -> None
