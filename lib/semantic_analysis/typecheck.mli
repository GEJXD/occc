val typecheck : Ast.t -> Ast.t

(* Type of a (possibly cast-annotated) expression; used by TACKY generation
   to size operands and lower conversions. *)
val get_type : Ast.exp -> Types.t

(* Look up a member of a defined struct by tag and name. *)
val struct_member : string -> string -> Types.struct_member option
