(* Pipeline stage and target selectors, plus per-compilation options. Options
   are an explicit record owned by Context (no global state); the driver builds
   one per invocation and threads it through the passes. *)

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

type t = {
  platform : target;
  debug : bool;
  opt_level : int; (* 0 = none, 1 = TACKY optimizations *)
  regalloc : bool; (* false = keep every value on the stack *)
  ssa : bool; (* true = construct SSA, then lower it before optimizing *)
}

val default : t
