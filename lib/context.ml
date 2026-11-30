(* Per-compilation context: a single place that owns the lifecycle of all the
   mutable state a compilation touches (symbol table, type/tag tables, the
   temporary-name counter, and the type checker's return-type context).

   The state itself still lives in the individual passes; this module centralizes
   resetting it so callers cannot forget a piece, and provides [with_fresh] to run
   a computation in an isolated, clean compilation state. *)

let reset () =
  Symbols.reset ();
  Types.reset_structs ();
  Unique_ids.reset ();
  Typecheck.reset ()

(* Run [f] starting from a clean compilation state, and leave a clean state
   behind afterwards. Useful for tests and for embedding one compilation inside
   another without leaking symbols/types/names between them. *)
let with_fresh f =
  reset ();
  Fun.protect ~finally:reset f
