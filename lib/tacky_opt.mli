val fold_constants : Context.t -> Tacky.instruction list -> Tacky.instruction list
val propagate_copies : Context.t -> Tacky.instruction list -> Tacky.instruction list
val simplify_algebra : Context.t -> Tacky.instruction list -> Tacky.instruction list
val thread_jumps : Context.t -> Tacky.instruction list -> Tacky.instruction list
val eliminate_redundant : Context.t -> Tacky.instruction list -> Tacky.instruction list
val rotate_loops : Context.t -> Tacky.instruction list -> Tacky.instruction list
val eliminate_unreachable : Context.t -> Tacky.instruction list -> Tacky.instruction list
val eliminate_dead_stores : Context.t -> Tacky.instruction list -> Tacky.instruction list
val optimize_body : Context.t -> Tacky.instruction list -> Tacky.instruction list
val optimize_program : Context.t -> Tacky.t -> Tacky.t