exception ParserError of string

val parser : Tokens.located list -> Ast.t
