(* Integer constant-expression evaluation at the operands' C types. Returns
   [None] for non-constant expressions or undefined behavior (division by
   zero, out-of-range shifts). [sizeof] does not evaluate its operand; supply
   [type_of] to resolve operand types from a symbol environment. *)

val is_comparison : Ast.binary_operator -> bool
val is_shift : Ast.binary_operator -> bool
val result_type : Ast.binary_operator -> Types.t -> Types.t
val eval_unop : Ast.unary_operator -> Int64.t -> Types.t -> Int64.t

val eval_binop :
  Types.tables -> Ast.binary_operator -> Int64.t -> Int64.t -> Types.t -> Int64.t option

val eval :
  ?type_of:(Ast.exp -> Types.t option) ->
  Types.tables ->
  Ast.exp ->
  (Int64.t * Types.t) option
