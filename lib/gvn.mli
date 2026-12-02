(** Global value numbering on SSA form. Assigns each computation a value number
    keyed by operator and operand value numbers (commutative operands sorted),
    and replaces a redundant computation with a copy of the earlier one that
    dominates it. Traverses the dominator tree with a scoped table so only
    dominating definitions are reused. Runs between Sccp.optimize and
    Ssa.destroy. *)

val optimize : Context.t -> Tacky.instruction list -> Tacky.instruction list
