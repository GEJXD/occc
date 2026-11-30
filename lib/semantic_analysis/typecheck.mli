val typecheck : Context.t -> Ast.t -> Ast.t

(* Type of a (possibly cast-annotated) expression; used by TACKY generation
   to size operands and lower conversions. *)
val get_type : Context.t -> Ast.exp -> Types.t

(* Look up a member of a defined struct by tag and name. *)
val struct_member : Context.t -> string -> string -> Types.struct_member option
