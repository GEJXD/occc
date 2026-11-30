(* Per-compilation context: an explicit value owning all the mutable state a
   compilation touches (layout tables and symbol tables). There is no global
   state; the driver creates a fresh context per translation unit and threads it
   through every pass, so compilations are isolated and reentrant. *)

type t = { types : Types.tables; symbols : Symbols.tables }

(* A fresh context. Also resets the temporary-name counter so each translation
   unit numbers its temporaries from zero. *)
let create () =
  Unique_ids.reset ();
  { types = Types.new_tables (); symbols = Symbols.new_tables () }
