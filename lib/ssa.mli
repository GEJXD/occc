(** Static single assignment construction and destruction for TACKY.

    [construct] places phi nodes at dominance frontiers and renames variables
    so each is assigned exactly once (address-taken and static variables stay
    in memory and are not renamed). [destroy] lowers phis back to copies,
    splitting critical edges so the copies land on the right predecessor.

    The pair is semantics-preserving: [destroy (construct params body)] feeds
    the ordinary (non-SSA) optimizing pipeline unchanged in meaning. SSA-based
    optimizations (SCCP, GVN) would run between the two. *)

val construct :
  Context.t -> string list -> Tacky.instruction list -> Tacky.instruction list

(** Remove unreachable blocks, simplify trivial phis, and discard unused
    pure definitions while the body is still in SSA form. *)
val cleanup : Context.t -> Tacky.instruction list -> Tacky.instruction list

(** Insert nonterminating instructions on an existing edge in labeled SSA.
    Return the updated body and the label of the effective predecessor.
    Splitting a multi-successor edge also updates the successor's phis. *)
val insert_on_edge :
  Context.t -> Tacky.instruction list -> pred:string -> succ:string ->
  Tacky.instruction list -> Tacky.instruction list * string

val destroy : Context.t -> Tacky.instruction list -> Tacky.instruction list
