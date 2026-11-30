(* Source locations. Every AST node carries the position where it began in the
   source so semantic diagnostics can report file:line:column. *)
type position = Lexing.position

let pp_position fmt (p : position) =
  if p <> Lexing.dummy_pos then
    Format.fprintf fmt "%s:%d:%d" p.Lexing.pos_fname p.Lexing.pos_lnum
      (p.Lexing.pos_cnum - p.Lexing.pos_bol + 1)
  else Format.fprintf fmt "<unknown>"

let show_position p = Format.asprintf "%a" pp_position p

type 'a located = { it : 'a; loc : position } [@@deriving show]

let string_of_pos p = show_position p

(* Raise a semantic error located at [loc]. Stays a [Failure] so existing
   handlers (the driver and the test suite) keep working; the message is
   prefixed with file:line:column. *)
let error loc msg = failwith (show_position loc ^ ": " ^ msg)

type unary_operator = Complement | Negate | Not | Plus [@@deriving show]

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
  | And
  | Or
  | Equal
  | NotEqual
  | LessThan
  | LessOrEqual
  | GreaterThan
  | GreaterOrEqual
[@@deriving show]

type compound_operator =
  | AddAssign (* += *)
  | SubtractAssign (* -= *)
  | MultiplyAssign (* *= *)
  | DivideAssign (* /= *)
  | ModAssign (* %= *)
  | BitAndAssign (* &= *)
  | BitOrAssign (* |= *)
  | BitXorAssign (* ^= *)
  | ShiftLeftAssign (* <<= *)
  | ShiftRightAssign (* >>= *)
[@@deriving show]

(* the exp type here are defined recursively, means that we should recursively
   parse the inner exp *)
type exp_node =
  | Constant of Int64.t * Types.t
  | Comma of exp * exp (* e1, e2: evaluate e1, result is e2 *)
  (* inserted by the type checker: convert inner expression to target type *)
  | Cast of Types.t * exp
  | Var of string
  | AddrOf of exp (* &lvalue *)
  | Deref of exp (* *pointer *)
  | StringLiteral of string (* decoded bytes; lowered to a static char array *)
  | Dot of exp * string (* struct member access: s.x; arrow desugars to deref *)
  | SizeOfType of Types.t (* sizeof(type) *)
  | SizeOfExp of exp (* sizeof expr; unevaluated *)
  | Unary of unary_operator * exp
  | Binary of binary_operator * exp * exp
  | Assignment of exp * exp
  | CompoundAssign of compound_operator * exp * exp
  | Conditional of { condition : exp; then_result : exp; else_result : exp }
  | FunCall of { f : exp; args : exp list }
  (* prefix: ++a / --a — increment/decrement then evaluate to new value *)
  | PreIncr of exp
  | PreDecr of exp
  (* postfix: a++ / a-- — increment/decrement but evaluate to old value *)
  | PostIncr of exp
  | PostDecr of exp
[@@deriving show]

and exp = exp_node located [@@deriving show]

type storage_class = Static | Extern | Typedef [@@deriving show]

(* Initializers: a single expression, or a brace-enclosed list for aggregates
   (arrays and structs). Nested lists initialize nested aggregates. *)
type init =
  | SingleInit of exp
  | CompoundInit of init list
[@@deriving show]

type variable_declaration = {
  name : string;
  t : Types.t;
  init : init option;
  storage_class : storage_class option;
  loc : position;
}
[@@deriving show]

type for_init = InitDecl of variable_declaration list | InitExp of exp option
[@@deriving show]

type statement_node =
  | Return of exp option (* None: return; in a void function *)
  | Expression of exp
  | If of {
      condition : exp;
      then_clause : statement;
      else_clause : statement option;
    }
  | Compound of block
  | Break of string
  | Continue of string
  | While of { condition : exp; body : statement; id : string }
  | DoWhile of { body : statement; condition : exp; id : string }
  | For of {
      init : for_init;
      condition : exp option;
      post : exp option;
      body : statement;
      id : string;
    }
  | Label of string * statement (* <identifier> ":" <statement> *)
  | Goto of string
  | Case of exp * statement (* "case" <exp> ":" <statement> *)
  | Default of statement (* "default" ":" <statement> *)
  | Switch of {
      condition : exp;
      body : statement;
      id : string;
      (* filled by Label_loops: (case value, target label) pairs and the
         optional default target; Case/Default nodes in the body are
         rewritten to Label nodes *)
      cases : (Int64.t * string) list;
      default : string option;
    }
  | Null (* a single semicolon, means do nothing *)
[@@deriving show]

and statement = statement_node located [@@deriving show]
and block_item = S of statement | D of declaration [@@deriving show]
and block = Block of block_item list [@@deriving show]

and function_declaration = {
  name : string;
  ret_type : Types.t;
  params : (string * Types.t) list;
  body : block option;
  storage_class : storage_class option;
  loc : position;
}
[@@deriving show]

and declaration_node =
  | FunDecl of function_declaration
  | VarDecl of variable_declaration
  | StructDecl of string * (string * Types.t) list
  (* typedef name -> aliased type; uses are expanded by the parser *)
  | TypedefDecl of string * Types.t
  (* an enum definition with no declarator; constants registered by parser *)
  | EnumDecl of string option
[@@deriving show]

and declaration = declaration_node located [@@deriving show]

type t = Program of declaration list [@@deriving show]
