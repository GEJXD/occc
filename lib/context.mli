(* Centralized lifecycle for the mutable per-compilation state. *)

(* Reset every piece of per-compilation state (symbols, type/tag tables,
   temporary-name counter, type-checker context). *)
val reset : unit -> unit

(* [with_fresh f] resets state, runs [f], and resets state again afterwards,
   so [f] runs in an isolated clean compilation environment. *)
val with_fresh : (unit -> 'a) -> 'a
