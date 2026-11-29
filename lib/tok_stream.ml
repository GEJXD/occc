(* A forward-only stream of located tokens. [position] reports the location
   of the most recently consumed token; [next_position] the location of the
   token about to be consumed. Both are used to build parser diagnostics. *)

type t = {
  mutable rest : Tokens.located list;
  mutable pos : Lexing.position;
}

exception End_of_stream

let of_list (tokens : Tokens.located list) =
  { rest = tokens; pos = Lexing.dummy_pos }

let position t = t.pos

let next_position t =
  match t.rest with
  | [] -> t.pos
  | { Tokens.pos; _ } :: _ -> pos

let take_token t =
  match t.rest with
  | [] -> raise End_of_stream
  | { Tokens.token; pos } :: rest ->
      t.rest <- rest;
      t.pos <- pos;
      token

let peek t =
  match t.rest with
  | [] -> raise End_of_stream
  | { Tokens.token; _ } :: _ -> token

let is_empty t = t.rest = []

let npeek n t =
  let rec take k = function
    | [] -> []
    | _ when k <= 0 -> []
    | { Tokens.token; _ } :: rest -> token :: take (k - 1) rest
  in
  take n t.rest