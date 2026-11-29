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

let platform = ref OS_X (* default to OS X *)
let debug = ref false

(* Optimization level: 0 = none, 1 = TACKY optimizations. *)
let opt_level = ref 0

(* Whether to run register allocation (false = everything on the stack). *)
let regalloc = ref true
