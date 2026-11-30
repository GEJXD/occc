(* Per-compilation unique-name generator, owned by Context (no global state). *)
type t

val create : unit -> t
val make_temporary : t -> string
val make_label : t -> string -> string
val make_named_temporary : t -> string -> string
