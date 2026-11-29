[@@@coverage exclude_file]

type t =
  (* tokens with contents *)
  | Identifier of string
  | Constant of Int64.t * Types.t
  (* fixed-width alias (int32_t, uint64_t, ...): spelling and underlying type *)
  | FixedWidthType of string * Types.t
  (* string literal: decoded bytes (no terminating NUL stored here) *)
  | StringLiteral of string
  (* Keywords *)
  | KWInt
  | KWLong
  | KWUnsigned
  | KWSigned
  | KWChar
  | KWShort
  | KWReturn
  | KWVoid
  | KWStruct
  | KWEnum
  | KWTypedef
  (* punctuations *)
  | OpenParen
  | CloseParen
  | OpenBrace
  | CloseBrace
  | Semicolon
  | OpenBracket (* [ *)
  | CloseBracket (* ] *)
  | Dot (* . *)
  | Arrow (* -> *)
  (* unary operators *)
  | Tilde
  | Hyphen
  (* increment / decrement *)
  | DoublePlus
  | DoubleHyphen
  (* binary operators *)
  | Plus
  | Star
  | Slash
  | Percent
  (* bitwise operators *)
  | Ampersand (* & *)
  | Pipe (* | *)
  | Caret (* ^ *)
  | LeftShift (* << *)
  | RightShift (* >> *)
  (* logical operator *)
  | Bang (* ! *)
  | LogicalAnd (* && *)
  | LogicalOr (* || *)
  | DoubleEqual (* == *)
  | NotEqual (* != *)
  | LessThan (* < *)
  | GreaterThan (* > *)
  | LessOrEqual (* <= *)
  | GreaterOrEqual (* >= *)
  (* local variables *)
  | EqualSign (* = *)
  (* compound assignment *)
  | PlusEqual (* += *)
  | HyphenEqual (* -= *)
  | StarEqual (* *= *)
  | SlashEqual (* /= *)
  | PercentEqual (* %= *)
  | AmpersandEqual (* &= *)
  | PipeEqual (* |= *)
  | CaretEqual (* ^= *)
  | LeftShiftEqual (* <<= *)
  | RightShiftEqual (* >>= *)
  (* control flow *)
  | KWIf
  | KWElse
  | QuestionMark (* ? *)
  | Colon (* : *)
  (* Loops *)
  | KWDo
  | KWWhile
  | KWFor
  | KWBreak
  | KWContinue
  (* function parameters *)
  | Comma (* , *)
  (* file scope *)
  | KWStatic
  | KWExtern
  (* goto and switch *)
  | KWGoto
  | KWSwitch
  | KWCase
  | KWDefault
  (* sizeof *)
  | KWSizeof
[@@deriving show]
(* ppx extension, construct a t.pp *)

(* A token together with its source location. *)
type located = { token : t; pos : Lexing.position }
