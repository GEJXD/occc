val allocate_function :
  Context.t -> ?dot:string -> Assembly.instruction list -> Assembly.instruction list

val allocate_program :
  Context.t -> ?dump_prefix:string -> Assembly.t -> Assembly.t