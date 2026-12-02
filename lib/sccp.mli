(** Sparse conditional constant propagation on SSA form. Propagates constants
    through a lattice (unknown / constant / overdefined) along executable
    edges. Folds proven constant definitions and branches. [Ssa.cleanup]
    removes unreachable blocks and repairs phi inputs. *)

val optimize : Context.t -> Tacky.instruction list -> Tacky.instruction list
