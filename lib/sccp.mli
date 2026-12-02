(** Sparse conditional constant propagation on SSA form. Propagates constants
    through a lattice (unknown / constant / overdefined) along executable
    edges. Rewrites constant definitions for the later TACKY cleanup to
    propagate to uses and prune dead branches. *)

val optimize : Context.t -> Tacky.instruction list -> Tacky.instruction list
