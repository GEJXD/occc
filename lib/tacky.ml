[@@@coverage exclude_file]

type unary_operator = Complement | Negate | Not [@@deriving show]

type binary_operator =
  | Add
  | Subtract
  | Multiply
  | Divide
  | Mod
  | BitAnd
  | BitOr
  | BitXor
  | ShiftLeft
  | ShiftRight
  | Equal
  | NotEqual
  | LessThan
  | LessOrEqual
  | GreaterThan
  | GreaterOrEqual
[@@deriving show]

(* Constants carry their type: codegen needs it to size immediates. Variable
   types live in the symbol table (every temporary is registered there). *)
type tacky_val = Constant of Int64.t * Types.t | Var of string
[@@deriving show]

type instruction =
  | Return of tacky_val option
  | Unary of { op : unary_operator; src : tacky_val; dst : tacky_val }
  | Binary of {
      op : binary_operator;
      src1 : tacky_val;
      src2 : tacky_val;
      dst : tacky_val;
    }
  | Copy of { src : tacky_val; dst : tacky_val }
  (* integer conversions; src/dst types come from the values themselves *)
  | SignExtend of { src : tacky_val; dst : tacky_val }
  | ZeroExtend of { src : tacky_val; dst : tacky_val }
  | Truncate of { src : tacky_val; dst : tacky_val }
  (* pointer operations *)
  | AddrOf of { src : string; dst : tacky_val } (* address of a variable *)
  | Load of { src : tacky_val; dst : tacky_val } (* dst = *src *)
  | Store of { src : tacky_val; dst : tacky_val } (* *dst = src *)
  | AddPtr of {
      ptr : tacky_val;
      index : tacky_val;
      scale : int; (* pointee size *)
      dst : tacky_val;
    }
  | Jump of string
  | JumpIfZero of tacky_val * string
  | JumpIfNotZero of tacky_val * string
  | Label of string
  (* dst means where to store the return value. e.g. result = foo(1, 2);
     f is a function symbol (direct call) or a function-pointer value
     (indirect call). *)
  | FunCall of { f : tacky_val; args : tacky_val list; dst : tacky_val }
  (* SSA form: dst = phi(v1 from predecessor label l1, v2 from l2, ...).
     Inserted by Ssa.construct, lowered back to copies by Ssa.destroy before
     codegen; the optimizing passes never see it. *)
  | Phi of { dst : tacky_val; sources : (string * tacky_val) list }
[@@deriving show]

type top_level =
  | Function of {
      name : string;
      global : bool;
      params : string list;
      body : instruction list;
    }
  | StaticVariable of {
      name : string;
      global : bool;
      t : Types.t;
      init : Types.static_init list;
    }
[@@deriving show]

type t = Program of top_level list [@@deriving show]

let type_of_val symbols = function
  | Constant (_, t) -> t
  | Var s -> (Symbols.get symbols s).t
