(* Per-compilation unique-name generator. The counter is an explicit value owned
   by the caller (see Context); there is no global state, so concurrent
   compilations each number their temporaries/labels independently. *)
type t = { mutable counter : int }

let create () = { counter = 0 }

let make_temporary ids =
  let n = ids.counter in
  ids.counter <- n + 1;
  "tmp." ^ string_of_int n

let make_label ids prefix =
  let n = ids.counter in
  ids.counter <- n + 1;
  prefix ^ "." ^ Int.to_string n

let make_named_temporary = make_label
