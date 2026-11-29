(* Single-pass scanner. Produces tokens annotated with source locations.
   Understands gcc -E line markers (# <line> "file") so diagnostics point at
   the original source, and handles comments itself so it also works on
   unpreprocessed input. *)

exception LexError of string

let keyword_of_string = function
  | "int" -> Some Tokens.KWInt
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
  | _ -> None

let is_ident_start c =
  (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c = '_'

let is_ident_char c = is_ident_start c || (c >= '0' && c <= '9')
let is_digit c = c >= '0' && c <= '9'
let is_octal c = c >= '0' && c <= '7'

let is_hex c =
  is_digit c || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')

(* Wrap an arbitrary-precision-enough OCaml int to signed 32-bit, matching
   the width of the C int we support. *)
let wrap32 n =
  let n = n land 0xFFFFFFFF in
  if n >= 0x80000000 then n - 0x100000000 else n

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
    let dstart = !i in
    while digit_ok () do
      advance ()
    done;
    if !i = dstart then error "invalid integer constant";
    if !base = 8 && (cur () = '8' || cur () = '9') then
      error "invalid octal digit in integer constant";
    if is_ident_char (cur ()) then
      error "invalid suffix on integer constant (only plain int is supported)";
    let digits = String.sub input dstart (!i - dstart) in
    let normalized =
      match !base with
      | 16 -> "0x" ^ digits
      | 8 -> "0o" ^ digits
      | _ -> digits
    in
    let v =
      try Int64.of_string normalized
      with Failure _ -> error "integer constant too large"
    in
    if v > 0xFFFFFFFFL then
      error "integer constant too large for 32-bit int";
    Tokens.Constant (wrap32 (Int64.to_int v))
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
        else scan_punct ()
      in
      loop ({ Tokens.token; pos } :: acc)
  in
  loop []

let token_to_string = function
  | Tokens.Identifier s -> Printf.sprintf "identifier(%s)" s
  | Tokens.Constant n -> Printf.sprintf "constant(%d)" n
  | Tokens.KWInt -> "int"
  | Tokens.KWReturn -> "return"
  | Tokens.KWVoid -> "void"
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