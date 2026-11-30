(* Single-pass scanner. Produces tokens annotated with source locations.
   Understands gcc -E line markers (# <line> "file") so diagnostics point at
   the original source, and handles comments itself so it also works on
   unpreprocessed input. *)

exception LexError of string

let keyword_of_string = function
  | "int" -> Some Tokens.KWInt
  | "long" -> Some Tokens.KWLong
  | "unsigned" -> Some Tokens.KWUnsigned
  | "signed" -> Some Tokens.KWSigned
  | "char" -> Some Tokens.KWChar
  | "short" -> Some Tokens.KWShort
  | "int8_t" -> Some (Tokens.FixedWidthType ("int8_t", Types.SChar))
  | "uint8_t" -> Some (Tokens.FixedWidthType ("uint8_t", Types.UChar))
  | "int16_t" -> Some (Tokens.FixedWidthType ("int16_t", Types.Short))
  | "uint16_t" -> Some (Tokens.FixedWidthType ("uint16_t", Types.UShort))
  | "int32_t" -> Some (Tokens.FixedWidthType ("int32_t", Types.Int))
  | "uint32_t" -> Some (Tokens.FixedWidthType ("uint32_t", Types.UInt))
  | "int64_t" -> Some (Tokens.FixedWidthType ("int64_t", Types.Long))
  | "uint64_t" -> Some (Tokens.FixedWidthType ("uint64_t", Types.ULong))
  | "return" -> Some Tokens.KWReturn
  | "void" -> Some Tokens.KWVoid
  | "if" -> Some Tokens.KWIf
  | "else" -> Some Tokens.KWElse
  | "do" -> Some Tokens.KWDo
  | "while" -> Some Tokens.KWWhile
  | "for" -> Some Tokens.KWFor
  | "break" -> Some Tokens.KWBreak
  | "continue" -> Some Tokens.KWContinue
  | "static" -> Some Tokens.KWStatic
  | "extern" -> Some Tokens.KWExtern
  | "goto" -> Some Tokens.KWGoto
  | "switch" -> Some Tokens.KWSwitch
  | "case" -> Some Tokens.KWCase
  | "default" -> Some Tokens.KWDefault
  | "sizeof" -> Some Tokens.KWSizeof
  | "struct" -> Some Tokens.KWStruct
  | "enum" -> Some Tokens.KWEnum
  | "typedef" -> Some Tokens.KWTypedef
  | _ -> None

let is_ident_start c =
  (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c = '_'

let is_ident_char c = is_ident_start c || (c >= '0' && c <= '9')
let is_digit c = c >= '0' && c <= '9'
let is_octal c = c >= '0' && c <= '7'

let is_hex c =
  is_digit c || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')

let digit_value c =
  if is_digit c then Char.code c - Char.code '0'
  else Char.code (Char.lowercase_ascii c) - Char.code 'a' + 10

(* C17 integer constant typing: pick the first candidate type whose range
   holds the value. [v] is the 64-bit bit pattern of the magnitude; a
   magnitude above 2^63-1 appears negative. Decimal literals never consider
   unsigned types unless a u suffix is present. *)
let fits_type t v =
  let open Int64 in
  match t with
  | Types.Int -> compare v (of_int32 Int32.min_int) >= 0 && compare v (of_int32 Int32.max_int) <= 0
  | Types.UInt -> compare v 0L >= 0 && compare v 0xFFFFFFFFL <= 0
  | Types.Long | Types.LLong -> compare v 0L >= 0
  | Types.ULong | Types.ULLong -> true
  | _ -> failwith "Internal error: not an integer constant type"

let constant_type ~base ~has_u ~n_l v =
  let candidates =
    match (has_u, n_l, base) with
    | false, 0, 10 -> Types.[ Int; Long; LLong ]
    | false, 0, _ -> Types.[ Int; UInt; Long; ULong; LLong; ULLong ]
    | true, 0, _ -> Types.[ UInt; ULong; ULLong ]
    | false, 1, 10 -> Types.[ Long; LLong ]
    | false, 1, _ -> Types.[ Long; ULong; LLong; ULLong ]
    | true, 1, _ -> Types.[ ULong; ULLong ]
    | false, 2, 10 -> Types.[ LLong ]
    | false, 2, _ -> Types.[ LLong; ULLong ]
    | true, 2, _ -> Types.[ ULLong ]
    | _ -> []
  in
  List.find_opt (fun t -> fits_type t v) candidates

let lexer ?(file = "<input>") (input : string) : Tokens.located list =
  let len = String.length input in
  let i = ref 0 in
  let lnum = ref 1 in
  let bol = ref 0 in
  let fname = ref file in
  let cur () = if !i < len then input.[!i] else '\000' in
  let at k = if !i + k < len then input.[!i + k] else '\000' in
  let advance () =
    if !i < len then begin
      if input.[!i] = '\n' then begin
        incr lnum;
        bol := !i + 1
      end;
      incr i
    end
  in
  let advance_n n =
    for _ = 1 to n do
      advance ()
    done
  in
  let error msg =
    raise
      (LexError
         (Printf.sprintf "%s:%d:%d: %s" !fname !lnum (!i - !bol + 1) msg))
  in
  let position () =
    {
      Lexing.pos_fname = !fname;
      pos_lnum = !lnum;
      pos_bol = !bol;
      pos_cnum = !i;
    }
  in
  let rec skip_ws () =
    match cur () with
    | ' ' | '\t' | '\r' | '\n' | '\011' | '\012' ->
        advance ();
        skip_ws ()
    | '/' when at 1 = '/' ->
        advance_n 2;
        skip_line_comment ()
    | '/' when at 1 = '*' ->
        advance_n 2;
        skip_block_comment ()
    | '#' when !i = !bol -> skip_line_marker ()
    | _ -> ()
  and skip_line_comment () =
    if !i < len && cur () <> '\n' then begin
      advance ();
      skip_line_comment ()
    end
    else skip_ws ()
  and skip_block_comment () =
    if !i >= len then error "unterminated comment"
    else if cur () = '*' && at 1 = '/' then begin
      advance_n 2;
      skip_ws ()
    end
    else begin
      advance ();
      skip_block_comment ()
    end
  and skip_line_marker () =
    (* gcc -E emits: # <linenum> "<filename>" [flags] *)
    advance ();
    while cur () = ' ' || cur () = '\t' do
      advance ()
    done;
    let num_start = !i in
    while is_digit (cur ()) do
      advance ()
    done;
    if !i = num_start then error "stray '#' in program";
    let n = int_of_string (String.sub input num_start (!i - num_start)) in
    while cur () = ' ' || cur () = '\t' do
      advance ()
    done;
    if cur () <> '"' then error "invalid line marker";
    advance ();
    let name_start = !i in
    while !i < len && cur () <> '"' && cur () <> '\n' do
      advance ()
    done;
    if cur () <> '"' then error "invalid line marker";
    let name = String.sub input name_start (!i - name_start) in
    advance ();
    while !i < len && cur () <> '\n' do
      advance ()
    done;
    if !i < len then advance ();
    fname := name;
    lnum := n;
    bol := !i;
    skip_ws ()
  in
  let scan_ident () =
    let start = !i in
    while is_ident_char (cur ()) do
      advance ()
    done;
    let text = String.sub input start (!i - start) in
    match keyword_of_string text with
    | Some kw -> kw
    | None -> Tokens.Identifier text
  in
  let scan_number () =
    let base = ref 10 in
    if cur () = '0' && (at 1 = 'x' || at 1 = 'X') then begin
      base := 16;
      advance_n 2
    end
    else if cur () = '0' && is_digit (at 1) then base := 8;
    let digit_ok () =
      match !base with
      | 16 -> is_hex (cur ())
      | 8 -> is_octal (cur ())
      | _ -> is_digit (cur ())
    in
    let acc = ref 0L in
    let dstart = !i in
    while digit_ok () do
      let d = Int64.of_int (digit_value (cur ())) in
      let b = Int64.of_int !base in
      (* reject magnitudes above 2^64-1 before they wrap *)
      if
        Int64.unsigned_compare !acc
          (Int64.unsigned_div (Int64.sub 0xFFFFFFFFFFFFFFFFL d) b)
        > 0
      then error "integer constant too large";
      acc := Int64.add (Int64.mul !acc b) d;
      advance ()
    done;
    if !i = dstart then error "invalid integer constant";
    if !base = 8 && (cur () = '8' || cur () = '9') then
      error "invalid octal digit in integer constant";
    let has_u = ref false and n_l = ref 0 in
    let suffix_done = ref false in
    while not !suffix_done do
      match cur () with
      | ('u' | 'U') when not !has_u ->
          has_u := true;
          advance ()
      | ('l' | 'L') when !n_l < 2 ->
          incr n_l;
          advance ()
      | 'l' | 'L' -> error "too many 'long' suffixes on integer constant"
      | _ -> suffix_done := true
    done;
    if is_ident_char (cur ()) then
      error "invalid suffix on integer constant";
    match constant_type ~base:!base ~has_u:!has_u ~n_l:!n_l !acc with
    | Some t -> Tokens.Constant (Types.normalize t !acc, t)
    | None -> error "integer constant too large for its type"
  in
  let scan_escape () =
    advance (); (* backslash *)
    match cur () with
    | 'a' -> advance (); 7
    | 'b' -> advance (); 8
    | 'f' -> advance (); 12
    | 'n' -> advance (); 10
    | 'r' -> advance (); 13
    | 't' -> advance (); 9
    | 'v' -> advance (); 11
    | '\\' -> advance (); 92
    | '\'' -> advance (); 39
    | '"' -> advance (); 34
    | '?' -> advance (); 63
    | c when is_octal c ->
        let v = ref 0 in
        for _ = 1 to 3 do
          if is_octal (cur ()) then begin
            v := (!v * 8) + (Char.code (cur ()) - Char.code '0');
            advance ()
          end
        done;
        if !v > 255 then error "octal escape sequence out of range";
        !v
    | 'x' ->
        advance ();
        let hstart = !i in
        let v = ref 0 in
        while is_hex (cur ()) do
          v := (!v * 16) + digit_value (cur ());
          if !v > 0x7FFFFFFF then
            error "hex escape sequence out of range";
          advance ()
        done;
        if !i = hstart then error "expected hex digit in escape sequence";
        !v
    | _ -> error "unknown escape sequence"
  in
  let scan_char () =
    advance (); (* opening quote *)
    let value =
      if cur () = '\\' then scan_escape ()
      else if cur () = '\000' || cur () = '\n' then
        error "unterminated character constant"
      else if cur () = '\'' then error "empty character constant"
      else begin
        let c = Char.code (cur ()) in
        advance ();
        c
      end
    in
    if cur () <> '\'' then error "multi-character character constant";
    advance ();
    (* character constants have type int in C *)
    Tokens.Constant (Int64.of_int value, Types.Int)
  in
  let scan_string () =
    advance (); (* opening quote *)
    let buf = Buffer.create 16 in
    while cur () <> '"' do
      if cur () = '\000' || cur () = '\n' then
        error "unterminated string literal";
      let c =
        if cur () = '\\' then scan_escape ()
        else begin
          let c = Char.code (cur ()) in
          advance ();
          c
        end
      in
      Buffer.add_char buf (Char.chr (c land 0xFF))
    done;
    advance (); (* closing quote *)
    Tokens.StringLiteral (Buffer.contents buf)
  in
  let scan_punct () =
    let c = cur () in
    match c with
    | '(' -> advance (); Tokens.OpenParen
    | ')' -> advance (); Tokens.CloseParen
    | '{' -> advance (); Tokens.OpenBrace
    | '}' -> advance (); Tokens.CloseBrace
    | ';' -> advance (); Tokens.Semicolon
    | ',' -> advance (); Tokens.Comma
    | '?' -> advance (); Tokens.QuestionMark
    | ':' -> advance (); Tokens.Colon
    | '~' -> advance (); Tokens.Tilde
    | '^' ->
        if at 1 = '=' then begin
          advance_n 2; Tokens.CaretEqual
        end
        else begin
          advance (); Tokens.Caret
        end
    | '<' -> (
        match at 1 with
        | '<' ->
            if at 2 = '=' then begin
              advance_n 3; Tokens.LeftShiftEqual
            end
            else begin
              advance_n 2; Tokens.LeftShift
            end
        | '=' -> advance_n 2; Tokens.LessOrEqual
        | _ -> advance (); Tokens.LessThan)
    | '>' -> (
        match at 1 with
        | '>' ->
            if at 2 = '=' then begin
              advance_n 3; Tokens.RightShiftEqual
            end
            else begin
              advance_n 2; Tokens.RightShift
            end
        | '=' -> advance_n 2; Tokens.GreaterOrEqual
        | _ -> advance (); Tokens.GreaterThan)
    | '+' -> (
        match at 1 with
        | '+' -> advance_n 2; Tokens.DoublePlus
        | '=' -> advance_n 2; Tokens.PlusEqual
        | _ -> advance (); Tokens.Plus)
    | '-' -> (
        match at 1 with
        | '-' -> advance_n 2; Tokens.DoubleHyphen
        | '=' -> advance_n 2; Tokens.HyphenEqual
        | '>' -> advance_n 2; Tokens.Arrow
        | _ -> advance (); Tokens.Hyphen)
    | '&' -> (
        match at 1 with
        | '&' -> advance_n 2; Tokens.LogicalAnd
        | '=' -> advance_n 2; Tokens.AmpersandEqual
        | _ -> advance (); Tokens.Ampersand)
    | '|' -> (
        match at 1 with
        | '|' -> advance_n 2; Tokens.LogicalOr
        | '=' -> advance_n 2; Tokens.PipeEqual
        | _ -> advance (); Tokens.Pipe)
    | '=' ->
        if at 1 = '=' then begin
          advance_n 2; Tokens.DoubleEqual
        end
        else begin
          advance (); Tokens.EqualSign
        end
    | '!' ->
        if at 1 = '=' then begin
          advance_n 2; Tokens.NotEqual
        end
        else begin
          advance (); Tokens.Bang
        end
    | '*' ->
        if at 1 = '=' then begin
          advance_n 2; Tokens.StarEqual
        end
        else begin
          advance (); Tokens.Star
        end
    | '/' ->
        if at 1 = '=' then begin
          advance_n 2; Tokens.SlashEqual
        end
        else begin
          advance (); Tokens.Slash
        end
    | '%' ->
        if at 1 = '=' then begin
          advance_n 2; Tokens.PercentEqual
        end
        else begin
          advance (); Tokens.Percent
        end
    | '[' -> advance (); Tokens.OpenBracket
    | ']' -> advance (); Tokens.CloseBracket
    | '.' -> advance (); Tokens.Dot
    | _ -> error (Printf.sprintf "unexpected character %s" (Char.escaped c))
  in
  let rec loop acc =
    skip_ws ();
    if !i >= len then List.rev acc
    else
      let pos = position () in
      let token =
        if is_ident_start (cur ()) then scan_ident ()
        else if is_digit (cur ()) then scan_number ()
        else if cur () = '\'' then scan_char ()
        else if cur () = '"' then scan_string ()
        else scan_punct ()
      in
      loop ({ Tokens.token; pos } :: acc)
  in
  loop []

let token_to_string tbl = function
  | Tokens.Identifier s -> Printf.sprintf "identifier(%s)" s
  | Tokens.Constant (v, t) ->
      Printf.sprintf "constant(%Ld:%s)" v (Types.to_string tbl t)
  | Tokens.StringLiteral s -> Printf.sprintf "string(%S)" s
  | Tokens.KWInt -> "int"
  | Tokens.KWLong -> "long"
  | Tokens.KWUnsigned -> "unsigned"
  | Tokens.KWSigned -> "signed"
  | Tokens.KWChar -> "char"
  | Tokens.KWShort -> "short"
  | Tokens.FixedWidthType (name, _) -> name
  | Tokens.KWReturn -> "return"
  | Tokens.KWVoid -> "void"
  | Tokens.KWStruct -> "struct"
  | Tokens.KWEnum -> "enum"
  | Tokens.KWTypedef -> "typedef"
  | Tokens.KWIf -> "if"
  | Tokens.KWElse -> "else"
  | Tokens.KWDo -> "do"
  | Tokens.KWWhile -> "while"
  | Tokens.KWFor -> "for"
  | Tokens.KWBreak -> "break"
  | Tokens.KWContinue -> "continue"
  | Tokens.KWStatic -> "static"
  | Tokens.KWExtern -> "extern"
  | Tokens.KWGoto -> "goto"
  | Tokens.KWSwitch -> "switch"
  | Tokens.KWCase -> "case"
  | Tokens.KWDefault -> "default"
  | Tokens.KWSizeof -> "sizeof"
  | Tokens.Semicolon -> ";"
  | Tokens.OpenBrace -> "{"
  | Tokens.CloseBrace -> "}"
  | Tokens.OpenParen -> "("
  | Tokens.CloseParen -> ")"
  | Tokens.Tilde -> "~"
  | Tokens.Hyphen -> "-"
  | Tokens.DoubleHyphen -> "--"
  | Tokens.DoublePlus -> "++"
  | Tokens.Plus -> "+"
  | Tokens.Star -> "*"
  | Tokens.Slash -> "/"
  | Tokens.Percent -> "%"
  | Tokens.LeftShift -> "<<"
  | Tokens.RightShift -> ">>"
  | Tokens.Pipe -> "|"
  | Tokens.Caret -> "^"
  | Tokens.Ampersand -> "&"
  | Tokens.Bang -> "!"
  | Tokens.LogicalAnd -> "&&"
  | Tokens.LogicalOr -> "||"
  | Tokens.DoubleEqual -> "=="
  | Tokens.NotEqual -> "!="
  | Tokens.LessThan -> "<"
  | Tokens.GreaterThan -> ">"
  | Tokens.LessOrEqual -> "<="
  | Tokens.GreaterOrEqual -> ">="
  | Tokens.EqualSign -> "="
  | Tokens.PlusEqual -> "+="
  | Tokens.HyphenEqual -> "-="
  | Tokens.StarEqual -> "*="
  | Tokens.SlashEqual -> "/="
  | Tokens.PercentEqual -> "%="
  | Tokens.AmpersandEqual -> "&="
  | Tokens.PipeEqual -> "|="
  | Tokens.CaretEqual -> "^="
  | Tokens.LeftShiftEqual -> "<<="
  | Tokens.RightShiftEqual -> ">>="
  | Tokens.QuestionMark -> "?"
  | Tokens.Colon -> ":"
  | Tokens.Comma -> ","
  | Tokens.OpenBracket -> "["
  | Tokens.CloseBracket -> "]"
  | Tokens.Dot -> "."
  | Tokens.Arrow -> "->"