(** Functions for reading streams of located tokens *)

type t

exception End_of_stream

val of_list : Tokens.located list -> t
val take_token : t -> Tokens.t
val peek : t -> Tokens.t
val is_empty : t -> bool
val npeek : int -> t -> Tokens.t list
val position : t -> Lexing.position
val next_position : t -> Lexing.position