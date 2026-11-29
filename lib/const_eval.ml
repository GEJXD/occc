(* Evaluates integer constant expressions (case labels, static and file-scope
   initializers). All arithmetic is performed at 32-bit width to match the
   target int. Returns None for expressions that are not constant or whose
   behavior is undefined (division by zero, out-of-range shifts). *)

let wrap32 = Lexer.wrap32

let eval_unop op c =
  match op with
  | Ast.Complement -> wrap32 (lnot c)
  | Ast.Negate -> wrap32 (-c)
  | Ast.Not -> if c = 0 then 1 else 0

let eval_binop op a b =
  match op with
  | Ast.Add -> Some (wrap32 (a + b))
  | Ast.Subtract -> Some (wrap32 (a - b))
  | Ast.Multiply -> Some (wrap32 (a * b))
  | Ast.Divide ->
      (* leave division by zero and INT_MIN / -1 to trap at runtime,
         exactly as the generated idiv would *)
      if b = 0 || (a = -0x80000000 && b = -1) then None
      else Some (wrap32 (a / b))
  | Ast.Mod ->
      if b = 0 || (a = -0x80000000 && b = -1) then None
      else Some (wrap32 (a mod b))
  | Ast.BitAnd -> Some (wrap32 (a land b))
  | Ast.BitOr -> Some (wrap32 (a lor b))
  | Ast.BitXor -> Some (wrap32 (a lxor b))
  | Ast.ShiftLeft ->
      if b < 0 || b >= 32 then None else Some (wrap32 (a lsl b))
  | Ast.ShiftRight ->
      if b < 0 || b >= 32 then None else Some (wrap32 (a asr b))
  | Ast.And -> Some (if a <> 0 && b <> 0 then 1 else 0)
  | Ast.Or -> Some (if a <> 0 || b <> 0 then 1 else 0)
  | Ast.Equal -> Some (if a = b then 1 else 0)
  | Ast.NotEqual -> Some (if a <> b then 1 else 0)
  | Ast.LessThan -> Some (if a < b then 1 else 0)
  | Ast.LessOrEqual -> Some (if a <= b then 1 else 0)
  | Ast.GreaterThan -> Some (if a > b then 1 else 0)
  | Ast.GreaterOrEqual -> Some (if a >= b then 1 else 0)

let rec eval = function
  | Ast.Constant c -> Some c
  | Ast.Unary (op, e) -> Option.map (eval_unop op) (eval e)
  | Ast.Binary (op, e1, e2) -> (
      match (eval e1, eval e2) with
      | Some a, Some b -> eval_binop op a b
      | _ -> None)
  | Ast.Conditional { condition; then_result; else_result } -> (
      match eval condition with
      | Some 0 -> eval else_result
      | Some _ -> eval then_result
      | None -> None)
  | _ -> None