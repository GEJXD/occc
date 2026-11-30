(* Pipeline stage and target selectors, plus the global compilation options.
   These are set once by the driver before a compilation and read by the
   passes; they are not thread-safe. *)

type stage =
  | Lex
  | Parse
  | Validate
  | Tacky
  | Codegen
  | Assembly
  | Obj
  | Executable

type target = OS_X | Linux

val platform : target ref
val debug : bool ref
val opt_level : int ref (* 0 = none, 1 = TACKY optimizations *)
val regalloc : bool ref (* false = keep every value on the stack *)
