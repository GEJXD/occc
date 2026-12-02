val fold_constants : Context.t -> Tacky.instruction list -> Tacky.instruction list
val to_ast_unop : Tacky.unary_operator -> Ast.unary_operator
val to_ast_binop : Tacky.binary_operator -> Ast.binary_operator
val is_mutable_var : Context.t -> string -> bool
val propagate_copies : Context.t -> Tacky.instruction list -> Tacky.instruction list
val simplify_algebra : Context.t -> Tacky.instruction list -> Tacky.instruction list
val thread_jumps : Context.t -> Tacky.instruction list -> Tacky.instruction list
val eliminate_redundant : Context.t -> Tacky.instruction list -> Tacky.instruction list
val rotate_loops : Context.t -> Tacky.instruction list -> Tacky.instruction list
val hoist_loop_invariants : Context.t -> Tacky.instruction list -> Tacky.instruction list
val reduce_induction_variables : Context.t -> Tacky.instruction list -> Tacky.instruction list
val eliminate_unreachable : Context.t -> Tacky.instruction list -> Tacky.instruction list
val eliminate_dead_stores : Context.t -> Tacky.instruction list -> Tacky.instruction list
val optimize_body : Context.t -> Tacky.instruction list -> Tacky.instruction list
val optimize_program : Context.t -> Tacky.t -> Tacky.t