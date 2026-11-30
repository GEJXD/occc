exception ParserError of string

val parser : Context.t -> Tokens.located list -> Ast.t
