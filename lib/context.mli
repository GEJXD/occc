(* Explicit per-compilation context owning the layout tables, symbol tables, and
   unique-name counter. Created fresh per translation unit and threaded through
   every pass; there is no global compilation state. *)

type t = {
  types : Types.tables;
  symbols : Symbols.tables;
  ids : Unique_ids.t;
}

val create : unit -> t
