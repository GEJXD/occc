(* Explicit per-compilation context owning the layout tables, symbol tables,
   unique-name counter, and options. Created fresh per translation unit and
   threaded through every pass; there is no global compilation state. *)

type t = {
  types : Types.tables;
  symbols : Symbols.tables;
  ids : Unique_ids.t;
  settings : Settings.t;
}

val create : ?settings:Settings.t -> unit -> t
