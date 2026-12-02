(** Partial redundancy elimination at joins in labeled TACKY SSA. An
    available expression is reused on incoming edges where its definition
    dominates the edge. Missing computations are inserted on the other edges
    and the original result becomes a phi. Only pure, total scalar operations
    with operands available on every incoming edge are eligible. *)
val optimize : Context.t -> Tacky.instruction list -> Tacky.instruction list
