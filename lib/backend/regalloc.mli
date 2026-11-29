val allocate_function :
  ?dot:string -> Assembly.instruction list -> Assembly.instruction list

val allocate_program : ?dump_prefix:string -> Assembly.t -> Assembly.t