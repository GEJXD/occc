val fold_constants : Tacky.instruction list -> Tacky.instruction list
val propagate_copies : Tacky.instruction list -> Tacky.instruction list
val simplify_algebra : Tacky.instruction list -> Tacky.instruction list
val thread_jumps : Tacky.instruction list -> Tacky.instruction list
val eliminate_redundant : Tacky.instruction list -> Tacky.instruction list
val rotate_loops : Tacky.instruction list -> Tacky.instruction list
val eliminate_unreachable : Tacky.instruction list -> Tacky.instruction list
val eliminate_dead_stores : Tacky.instruction list -> Tacky.instruction list
val optimize_body : Tacky.instruction list -> Tacky.instruction list
val optimize_program : Tacky.t -> Tacky.t