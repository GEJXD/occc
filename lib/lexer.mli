exception LexError of string

val lexer : ?file:string -> string -> Tokens.located list
val token_to_string : Types.tables -> Tokens.t -> string