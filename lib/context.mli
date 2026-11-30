(* Explicit per-compilation context owning the layout and symbol tables.
   Created fresh per translation unit and threaded through every pass; there is
   no global compilation state. *)

type t = { types : Types.tables; symbols : Symbols.tables }

val create : unit -> t
