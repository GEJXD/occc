exception LexError of string

val lexer : ?file:string -> string -> Tokens.located list
val token_to_string : Tokens.t -> string
val wrap32 : int -> int