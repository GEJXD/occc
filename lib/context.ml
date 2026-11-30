(* Per-compilation context: an explicit value owning all the mutable state a
   compilation touches (layout tables, symbol tables, the unique-name counter)
   plus its options. There is no global state; the driver creates a fresh
   context per translation unit and threads it through every pass, so
   compilations are isolated and reentrant. *)

type t = {
  types : Types.tables;
  symbols : Symbols.tables;
  ids : Unique_ids.t;
  settings : Settings.t;
}

(* A fresh context: empty tables, a name counter starting at zero, and the given
   options (defaulting to Settings.default). *)
let create ?(settings = Settings.default) () =
  {
    types = Types.new_tables ();
    symbols = Symbols.new_tables ();
    ids = Unique_ids.create ();
    settings;
  }
