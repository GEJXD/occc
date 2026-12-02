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

(* Per-compilation options, owned by the caller (see Context). No global state:
   each translation unit carries its own settings, so concurrent compilations
   may use different optimization levels / targets. *)
type t = {
  platform : target;
  debug : bool;
  opt_level : int; (* 0 = none, 1 = TACKY optimizations *)
  regalloc : bool; (* false = keep every value on the stack *)
  ssa : bool;
}

let default =
  { platform = OS_X; debug = false; opt_level = 0; regalloc = true; ssa = false }
