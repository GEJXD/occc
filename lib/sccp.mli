(** Sparse conditional constant propagation on SSA form. Propagates constants
    through a lattice (unknown / constant / overdefined) while discovering
    which blocks are executable, so constants flow only along reachable paths
    and dead branches are pruned. Runs between Ssa.construct and Ssa.destroy. *)

val optimize : Context.t -> Tacky.instruction list -> Tacky.instruction list
