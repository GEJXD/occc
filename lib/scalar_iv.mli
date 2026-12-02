(** Strength-reduce integer products of a basic induction variable and a loop
    invariant in labeled TACKY SSA. *)
val optimize : Context.t -> Tacky.instruction list -> Tacky.instruction list
