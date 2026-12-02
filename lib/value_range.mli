(** Propagate integer intervals through labeled SSA and simplify operations
    on proven nonnegative values. Control-flow edges and phi inputs are kept. *)
val optimize : Context.t -> Tacky.instruction list -> Tacky.instruction list
