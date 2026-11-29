module T = struct
  include Tokens
end

exception ParserError of string

module Private = struct
  type expected = Tok of T.t | Name of string

  let pp_pos fmt pos =
    if pos <> Lexing.dummy_pos then
      Format.fprintf fmt "%s:%d:%d: " pos.Lexing.pos_fname pos.Lexing.pos_lnum
        (pos.Lexing.pos_cnum - pos.Lexing.pos_bol + 1)

  let pp_expected fmt = function
    | Tok token -> T.pp fmt token
    | Name s -> Format.pp_print_string fmt s

  let raise_error ~pos ~expected ~actual =
    let msg =
      Format.asprintf "%aExpected %a but found %a" pp_pos pos pp_expected
        expected T.pp actual
    in
    raise (ParserError msg)

  (* remove next token and verify it's what we expected. if not, raise an
     error *)
  let expect expected tokens =
    let actual = Tok_stream.take_token tokens in
    if actual <> expected then
      raise_error ~pos:(Tok_stream.position tokens) ~expected:(Tok expected)
        ~actual
    else ()

  (* <identifier> ::= ? An identifier token ? *)
  let parse_id tokens =
    match Tok_stream.take_token tokens with
    | T.Identifier x -> x
    | other ->
        raise_error ~pos:(Tok_stream.position tokens)
          ~expected:(Name "an identifier") ~actual:other

  (* ---- typedef / enumeration-constant environment ----
     Both live in the ordinary-identifier namespace and obey block scope. The
     parser consults them to tell type names from variables (the "lexer hack")
     and to fold enumeration constants into integer literals. Each scope frame
     records undo actions so bindings are restored when a block exits. File
     scope is the empty stack. Reset at the start of every parse. *)
  let typedefs : (string, Types.t * int) Hashtbl.t = Hashtbl.create 8
  let enum_consts : (string, Int64.t * int) Hashtbl.t = Hashtbl.create 8
  let scope_stack : (unit -> unit) list list ref = ref []

  let reset_env () =
    Hashtbl.reset typedefs;
    Hashtbl.reset enum_consts;
    scope_stack := []

  let current_depth () = List.length !scope_stack
  let push_scope () = scope_stack := [] :: !scope_stack

  let pop_scope () =
    match !scope_stack with
    | frame :: rest ->
        List.iter (fun undo -> undo ()) (List.rev frame);
        scope_stack := rest
    | [] -> ()

  let push_undo undo =
    match !scope_stack with
    | frame :: rest -> scope_stack := (undo :: frame) :: rest
    | [] -> ()

  let is_typedef_name = function
    | T.Identifier name -> Hashtbl.mem typedefs name
    | _ -> false

  (* Declaring a variable / function / parameter shadows any visible typedef or
     enumeration constant of the same name; at file scope that is a
     redeclaration error instead. *)
  let declare_ordinary_name name =
    let depth = current_depth () in
    let shadow table =
      match Hashtbl.find_opt table name with
      | Some prev ->
          if depth = 0 then
            raise
              (ParserError
                 ("'" ^ name ^ "' redeclared as different kind of symbol"));
          push_undo (fun () -> Hashtbl.replace table name prev);
          Hashtbl.remove table name
      | None -> ()
    in
    shadow typedefs;
    shadow enum_consts

  let register_typedef name t =
    let depth = current_depth () in
    (match Hashtbl.find_opt enum_consts name with
    | Some (_, d) when d = depth ->
        raise
          (ParserError ("'" ^ name ^ "' redeclared as different kind of symbol"))
    | _ -> ());
    match Hashtbl.find_opt typedefs name with
    | Some (prev_t, d) when d = depth ->
        (* C17 allows redefining a typedef to the same type in the same scope *)
        if prev_t <> t then
          raise
            (ParserError
               ("typedef redefinition of '" ^ name ^ "' with a different type"))
    | prev ->
        push_undo (fun () ->
            match prev with
            | Some p -> Hashtbl.replace typedefs name p
            | None -> Hashtbl.remove typedefs name);
        Hashtbl.replace typedefs name (t, depth)

  let register_enum_const name v =
    let depth = current_depth () in
    (match Hashtbl.find_opt typedefs name with
    | Some (_, d) when d = depth ->
        raise
          (ParserError ("'" ^ name ^ "' redeclared as different kind of symbol"))
    | _ -> ());
    match Hashtbl.find_opt enum_consts name with
    | Some (_, d) when d = depth ->
        raise
          (ParserError ("redefinition of enumeration constant '" ^ name ^ "'"))
    | prev ->
        push_undo (fun () ->
            match prev with
            | Some p -> Hashtbl.replace enum_consts name p
            | None -> Hashtbl.remove enum_consts name);
        Hashtbl.replace enum_consts name (v, depth)

  (* A specifier is a plain keyword token, a parsed struct/enum specifier, or a
     typedef name; the latter three carry their resolved type. *)
  type spec =
    | TSpec of T.t
    | StructSpec of Types.t
    | TypedefSpec of Types.t
    | EnumSpec of string option * bool (* tag, has a defining body *)

  let is_resolved_spec = function
    | StructSpec _ | TypedefSpec _ | EnumSpec _ -> true
    | _ -> false

  (* check whether a token is a type specifier (includes typedef names) *)
  let is_type_specifier = function
    | T.KWInt | T.KWLong | T.KWUnsigned | T.KWSigned | T.KWChar | T.KWShort
    | T.KWVoid | T.KWStruct | T.KWEnum | T.FixedWidthType _ ->
        true
    | T.Identifier name -> Hashtbl.mem typedefs name
    | _ -> false

  let is_specifier tok =
    is_type_specifier tok
    ||
    match tok with
    | T.KWStatic | T.KWExtern | T.KWTypedef -> true
    | _ -> false

  let parse_storage_class = function
    | T.KWExtern -> Ast.Extern
    | T.KWStatic -> Ast.Static
    | T.KWTypedef -> Ast.Typedef
    | other ->
        raise_error ~pos:Lexing.dummy_pos
          ~expected:(Name "a storage class specifier") ~actual:other

  (* Map a list of type specifiers to a type. A struct/enum/typedef specifier
     stands alone. Otherwise reject repeated keywords and invalid combinations
     (long long, signed unsigned, char int, ...). Fixed-width names are complete
     types. *)
  let type_of_specifiers type_specs =
    match type_specs with
    | [ StructSpec t ] -> t
    | [ TypedefSpec t ] -> t
    | [ EnumSpec _ ] -> Types.Int
    | [ TSpec (T.FixedWidthType (_, t)) ] -> t
    | [ TSpec T.KWVoid ] -> Types.Void
    | _ ->
        if List.exists is_resolved_spec type_specs then
          raise (ParserError "Invalid type specifier");
        let toks =
          List.map
            (function TSpec t -> t | _ -> assert false)
            type_specs
        in
        if
          List.exists
            (function T.FixedWidthType _ | T.KWVoid -> true | _ -> false)
            toks
        then raise (ParserError "Invalid type specifier");
        let count tok = List.length (List.filter (fun t -> t = tok) toks) in
        let n_int = count T.KWInt
        and n_long = count T.KWLong
        and n_short = count T.KWShort
        and n_unsigned = count T.KWUnsigned
        and n_signed = count T.KWSigned
        and n_char = count T.KWChar in
        if
          toks = []
          || n_int > 1 || n_long > 1 || n_short > 1 || n_unsigned > 1
          || n_signed > 1 || n_char > 1
          || (n_unsigned > 0 && n_signed > 0)
          || (n_char > 0 && (n_int > 0 || n_long > 0 || n_short > 0))
          || (n_short > 0 && n_long > 0)
        then raise (ParserError "Invalid type specifier");
        match (n_char, n_long, n_short, n_unsigned) with
        | 1, 0, 0, 0 -> if n_signed = 1 then Types.SChar else Types.Char
        | 1, 0, 0, 1 -> Types.UChar
        | 0, 0, 1, 0 -> Types.Short
        | 0, 0, 1, 1 -> Types.UShort
        | 0, 0, 0, 0 -> Types.Int
        | 0, 0, 0, 1 -> Types.UInt
        | 0, 1, 0, 0 -> Types.Long
        | 0, 1, 0, 1 -> Types.ULong
        | _ -> raise (ParserError "Invalid type specifier")

  let parse_type_and_storage_class specifier_list =
    let type_specs, storage_classes =
      List.partition
        (fun s ->
          match s with
          | StructSpec _ | TypedefSpec _ | EnumSpec _ -> true
          | TSpec t -> is_type_specifier t)
        specifier_list
    in
    let t = type_of_specifiers type_specs in
    let storage_class =
      match storage_classes with
      | [] -> None
      | [ TSpec sc ] -> Some (parse_storage_class sc)
      | _ -> raise (ParserError "Invalid storage class")
    in
    (t, storage_class)

  let get_precedence = function
    | T.Star | T.Slash | T.Percent -> Some 50
    | T.Plus | T.Hyphen -> Some 45
    | T.LeftShift | T.RightShift -> Some 40
    | T.LessThan | T.LessOrEqual | T.GreaterThan | T.GreaterOrEqual -> Some 35
    | T.DoubleEqual | T.NotEqual -> Some 30
    | T.Ampersand -> Some 29
    | T.Caret -> Some 28
    | T.Pipe -> Some 27
    | T.LogicalAnd -> Some 10
    | T.LogicalOr -> Some 5
    | T.QuestionMark -> Some 3
    | T.EqualSign | T.PlusEqual | T.HyphenEqual | T.StarEqual | T.SlashEqual
    | T.PercentEqual | T.AmpersandEqual | T.PipeEqual | T.CaretEqual
    | T.LeftShiftEqual | T.RightShiftEqual ->
        Some 1
    | _ -> None

  let parse_int tokens =
    match Tok_stream.take_token tokens with
    | T.Constant (v, t) -> Ast.Constant (v, t)
    | other ->
        raise_error ~pos:(Tok_stream.position tokens)
          ~expected:(Name "a constant") ~actual:other

  (* <unop> ::= "-" | "+" | "~" | "!" *)
  let parse_unop tokens =
    match Tok_stream.take_token tokens with
    | T.Tilde -> Ast.Complement
    | T.Hyphen -> Ast.Negate
    | T.Bang -> Ast.Not
    | T.Plus -> Ast.Plus
    | other ->
        raise_error ~pos:(Tok_stream.position tokens)
          ~expected:(Name "a unary operator") ~actual:other

  let parse_binop tokens =
    match Tok_stream.take_token tokens with
    | T.Plus -> Ast.Add
    | T.Hyphen -> Ast.Subtract
    | T.Star -> Ast.Multiply
    | T.Slash -> Ast.Divide
    | T.Percent -> Ast.Mod
    | T.Pipe -> Ast.BitOr
    | T.Caret -> Ast.BitXor
    | T.Ampersand -> Ast.BitAnd
    | T.LeftShift -> Ast.ShiftLeft
    | T.RightShift -> Ast.ShiftRight
    | T.LogicalAnd -> Ast.And
    | T.LogicalOr -> Ast.Or
    | T.DoubleEqual -> Ast.Equal
    | T.NotEqual -> Ast.NotEqual
    | T.LessThan -> Ast.LessThan
    | T.LessOrEqual -> Ast.LessOrEqual
    | T.GreaterThan -> Ast.GreaterThan
    | T.GreaterOrEqual -> Ast.GreaterOrEqual
    | other ->
        raise_error ~pos:(Tok_stream.position tokens)
          ~expected:(Name "a binary operator") ~actual:other

  let parse_comop tokens =
    match Tok_stream.take_token tokens with
    | T.PlusEqual -> Ast.AddAssign
    | T.HyphenEqual -> Ast.SubtractAssign
    | T.StarEqual -> Ast.MultiplyAssign
    | T.SlashEqual -> Ast.DivideAssign
    | T.PercentEqual -> Ast.ModAssign
    | T.AmpersandEqual -> Ast.BitAndAssign
    | T.PipeEqual -> Ast.BitOrAssign
    | T.CaretEqual -> Ast.BitXorAssign
    | T.LeftShiftEqual -> Ast.ShiftLeftAssign
    | T.RightShiftEqual -> Ast.ShiftRightAssign
    | other ->
        raise_error ~pos:(Tok_stream.position tokens)
          ~expected:(Name "a compound operator") ~actual:other

  let is_compound_assignment = function
    | T.PlusEqual | T.HyphenEqual | T.StarEqual | T.SlashEqual | T.PercentEqual
    | T.AmpersandEqual | T.PipeEqual | T.CaretEqual | T.LeftShiftEqual
    | T.RightShiftEqual ->
        true
    | _ -> false

  (* ---- declarators ----
     A declarator is parsed into a tree, then [process_declarator] folds it
     into a type wrapped around the base (specifier) type, extracting the
     declared name. Pointer prefixes wrap the base; array/function suffixes
     derive from it; parentheses are transparent. This handles arbitrary
     combinations such as function pointers and pointers to arrays. *)
  type declarator =
    | DIdent of string
    | DAbstract (* no identifier: type names and unnamed parameters *)
    | DPointer of declarator
    | DParen of declarator
    | DArray of declarator * int (* -1 = omitted size *)
    | DFun of declarator * (string option * Types.t) list

  (* Array and function parameters adjust to pointers. *)
  let decay_param = function
    | Types.Array (elem, _) -> Types.Pointer elem
    | Types.FunType _ as ft -> Types.Pointer ft
    | t -> t

  (* Returns (name, type, innermost-function params). The third component is
     the parameter list of the function being declared when the result type is
     a function type; it is the innermost function declarator on the spine. *)
  let rec process_declarator decl base_t =
    match decl with
    | DIdent name -> (Some name, base_t, None)
    | DAbstract -> (None, base_t, None)
    | DPointer inner -> process_declarator inner (Types.Pointer base_t)
    | DParen inner -> process_declarator inner base_t
    | DArray (inner, size) ->
        if Types.is_funtype base_t then
          raise (ParserError "Array of functions is not allowed");
        process_declarator inner (Types.Array (base_t, size))
    | DFun (inner, params) ->
        if Types.is_array base_t || Types.is_funtype base_t then
          raise
            (ParserError "Function returning an array or function is not allowed");
        let params = List.map (fun (n, t) -> (n, decay_param t)) params in
        let derived =
          Types.FunType
            { param_types = List.map snd params; ret_type = base_t }
        in
        let name, t, inner_params = process_declarator inner derived in
        let fun_params =
          match inner_params with Some _ -> inner_params | None -> Some params
        in
        (name, t, fun_params)

  (* Enumeration constant values must be representable as an int. *)
  let enum_value_fits_int v t =
    if Types.is_unsigned t then
      Int64.unsigned_compare v (Int64.of_int32 Int32.max_int) <= 0
    else
      Int64.compare v (Int64.of_int32 Int32.min_int) >= 0
      && Int64.compare v (Int64.of_int32 Int32.max_int) <= 0

  (* Specifier, declarator, type-name and expression parsing are mutually
     recursive: a struct member or array dimension can contain an expression,
     and an expression can contain a cast/sizeof with a type name. *)
  let rec parse_specifier tokens =
    let tok = Tok_stream.peek tokens in
    if tok = T.KWStruct then StructSpec (parse_struct_specifier tokens)
    else if tok = T.KWEnum then begin
      let tag, has_body = parse_enum_specifier tokens in
      EnumSpec (tag, has_body)
    end
    else if is_typedef_name tok then begin
      let name = parse_id tokens in
      TypedefSpec (fst (Hashtbl.find typedefs name))
    end
    else
      let spec = Tok_stream.take_token tokens in
      if is_specifier spec then TSpec spec
      else
        raise_error ~pos:(Tok_stream.position tokens)
          ~expected:(Name "a type or storage-class specifier") ~actual:spec

  and parse_specifier_list tokens =
    let spec = parse_specifier tokens in
    let rec loop acc has_type =
      let tok = Tok_stream.peek tokens in
      (* A typedef name denotes a complete type, so it can only act as a
         specifier when no type specifier precedes it; otherwise it is the
         declarator's name (e.g. the T in `typedef long T;`). *)
      if is_specifier tok && not (is_typedef_name tok && has_type) then
        let s = parse_specifier tokens in
        let has_type' =
          has_type || (match s with TSpec t -> is_type_specifier t | _ -> true)
        in
        loop (s :: acc) has_type'
      else List.rev acc
    in
    loop [ spec ]
      (match spec with TSpec t -> is_type_specifier t | _ -> true)

  and parse_type_specifier_list tokens =
    let spec = parse_specifier tokens in
    (match spec with
    | StructSpec _ | TypedefSpec _ | EnumSpec _ -> ()
    | TSpec t ->
        if not (is_type_specifier t) then
          raise_error ~pos:(Tok_stream.position tokens)
            ~expected:(Name "a type specifier") ~actual:t);
    let rec loop acc has_type =
      let tok = Tok_stream.peek tokens in
      if is_type_specifier tok && not (is_typedef_name tok && has_type) then
        let s = parse_specifier tokens in
        let has_type' =
          has_type || (match s with TSpec t -> is_type_specifier t | _ -> true)
        in
        loop (s :: acc) has_type'
      else List.rev acc
    in
    loop [ spec ]
      (match spec with TSpec t -> is_type_specifier t | _ -> true)

  (* "struct" <tag> [ "{" { <member> } "}" ]. A body lays out and registers
     the struct immediately so later sizeof / array dimensions can use it. *)
  and parse_struct_specifier tokens =
    let _ = Tok_stream.take_token tokens in (* struct *)
    let tag = parse_id tokens in
    if Tok_stream.peek tokens = T.OpenBrace then begin
      let _ = Tok_stream.take_token tokens in
      let members = parse_struct_members tokens in
      expect T.CloseBrace tokens;
      Types.define_struct tag members;
      Types.Structure tag
    end
    else Types.Structure tag

  and parse_struct_members tokens =
    if Tok_stream.peek tokens = T.CloseBrace then []
    else
      let m = parse_member tokens in
      m :: parse_struct_members tokens

  and parse_member tokens =
    let specs = parse_specifier_list tokens in
    let base_t, storage_class = parse_type_and_storage_class specs in
    if storage_class <> None then
      raise (ParserError "Storage class not allowed on a struct member");
    let decl = parse_declarator tokens in
    let name_opt, t, _ = process_declarator decl base_t in
    let name =
      match name_opt with
      | Some n -> n
      | None -> raise (ParserError "Struct member must have a name")
    in
    if Types.is_funtype t then
      raise (ParserError "Struct member cannot have a function type");
    expect T.Semicolon tokens;
    (name, t)

  (* "enum" [tag] [ "{" <enumerator> {"," <enumerator>} "}" ]. Registers the
     tag and each enumeration constant (an ordinary-identifier int constant)
     as it is parsed, so later constant expressions can use them. *)
  and parse_enum_specifier tokens =
    let _ = Tok_stream.take_token tokens in (* enum *)
    let tag =
      match Tok_stream.peek tokens with
      | T.Identifier _ -> Some (parse_id tokens)
      | _ -> None
    in
    if Tok_stream.peek tokens = T.OpenBrace then begin
      let _ = Tok_stream.take_token tokens in
      parse_enumerator_list tokens;
      expect T.CloseBrace tokens;
      (match tag with Some t -> Types.define_enum t | None -> ());
      (tag, true)
    end
    else
      match tag with
      | Some t when Types.enum_defined t -> (Some t, false)
      | Some t -> raise (ParserError ("Incomplete enum type '" ^ t ^ "'"))
      | None -> raise (ParserError "Enum specifier requires a tag or a body")

  and parse_enumerator_list tokens =
    let rec loop next_value =
      let name = parse_id tokens in
      let value =
        if Tok_stream.peek tokens = T.EqualSign then begin
          let _ = Tok_stream.take_token tokens in
          let e = parse_exp 0 tokens in
          match Const_eval.eval e with
          | Some (v, t) ->
              if not (enum_value_fits_int v t) then
                raise
                  (ParserError "Enumeration value not representable as an int");
              v
          | None ->
              raise
                (ParserError "Enumerator value is not a constant expression")
        end
        else next_value
      in
      if not (enum_value_fits_int value Types.Int) then
        raise (ParserError "Enumeration value not representable as an int");
      register_enum_const name value;
      if Tok_stream.peek tokens = T.Comma then begin
        let _ = Tok_stream.take_token tokens in
        if Tok_stream.peek tokens <> T.CloseBrace then
          loop (Int64.add value 1L)
      end
    in
    loop 0L

  and parse_type_name tokens =
    let base_t = type_of_specifiers (parse_type_specifier_list tokens) in
    let decl = parse_declarator tokens in
    let name_opt, t, _ = process_declarator decl base_t in
    if name_opt <> None then
      raise (ParserError "Type name cannot declare an identifier");
    t

  (* <declarator> ::= "*" <declarator> | <direct-declarator> *)
  and parse_declarator tokens =
    if Tok_stream.peek tokens = T.Star then begin
      let _ = Tok_stream.take_token tokens in
      DPointer (parse_declarator tokens)
    end
    else parse_direct_declarator tokens

  and parse_direct_declarator tokens =
    let base =
      match Tok_stream.peek tokens with
      | T.OpenParen ->
          let _ = Tok_stream.take_token tokens in
          let inner = parse_declarator tokens in
          expect T.CloseParen tokens;
          DParen inner
      | T.Identifier _ -> DIdent (parse_id tokens)
      | _ -> DAbstract
    in
    let seen_array = ref false in
    parse_declarator_suffixes base seen_array tokens

  (* <direct-declarator> ::= ... { "(" <param-list> ")" | "[" [const] "]" } *)
  and parse_declarator_suffixes decl seen_array tokens =
    match Tok_stream.peek tokens with
    | T.OpenParen ->
        let _ = Tok_stream.take_token tokens in
        let params = parse_param_list tokens in
        expect T.CloseParen tokens;
        parse_declarator_suffixes (DFun (decl, params)) seen_array tokens
    | T.OpenBracket ->
        let _ = Tok_stream.take_token tokens in
        let size = parse_array_size tokens in
        if size = -1 && !seen_array then
          raise (ParserError "Only the first array dimension may be omitted");
        seen_array := true;
        expect T.CloseBracket tokens;
        parse_declarator_suffixes (DArray (decl, size)) seen_array tokens
    | _ -> decl

  (* An array dimension: a positive constant expression, or omitted (-1). *)
  and parse_array_size tokens =
    if Tok_stream.peek tokens = T.CloseBracket then -1
    else
      let e = parse_exp 0 tokens in
      match Const_eval.eval e with
      | Some (v, _) ->
          if v < 0L then raise (ParserError "Array size must not be negative");
          if v = 0L then raise (ParserError "Array size must be positive");
          Int64.to_int v
      | None -> raise (ParserError "Array size is not a constant expression")

  (* <param-list> ::= "void" | <specifiers> <declarator>
     {"," <specifiers> <declarator> }. Parameters may be abstract (unnamed);
     array/function parameters are adjusted to pointers during processing. *)
  and parse_param_list tokens =
    if Tok_stream.npeek 2 tokens = [ T.KWVoid; T.CloseParen ] then
      let _ = Tok_stream.take_token tokens in
      []
    else
      let rec param_loop () =
        let base_t = type_of_specifiers (parse_type_specifier_list tokens) in
        let decl = parse_declarator tokens in
        let n, t, _ = process_declarator decl base_t in
        if Tok_stream.peek tokens = T.Comma then
          let _ = Tok_stream.take_token tokens in
          (n, t) :: param_loop ()
        else [ (n, t) ]
      in
      param_loop ()

  (* <primary> ::= <int> | <string> | <identifier> | "(" <exp> ")" *)
  and parse_primary tokens =
    match Tok_stream.peek tokens with
    | T.Constant _ -> parse_int tokens
    | T.StringLiteral s ->
        let _ = Tok_stream.take_token tokens in
        (* adjacent string literals concatenate *)
        let rec concat acc =
          match Tok_stream.peek tokens with
          | T.StringLiteral s2 ->
              let _ = Tok_stream.take_token tokens in
              concat (acc ^ s2)
          | _ -> acc
        in
        Ast.StringLiteral (concat s)
    | T.Identifier _ ->
        let id = parse_id tokens in
        if Hashtbl.mem enum_consts id then
          Ast.Constant (fst (Hashtbl.find enum_consts id), Types.Int)
        else Ast.Var id
    | T.OpenParen ->
        let _ = Tok_stream.take_token tokens in
        let expr = parse_exp 0 tokens in
        expect T.CloseParen tokens;
        expr
    | other ->
        raise_error ~pos:(Tok_stream.next_position tokens)
          ~expected:(Name "a primary expression") ~actual:other

  (* <postfix> ::= <primary> { "++" | "--" | "[" <exp> "]" | "." <id>
     | "->" <id> | "(" [args] ")" }. Subscript desugars to deref(a + i); arrow
     to deref(p).x; a call applies to any postfix expression (so both f(x) and
     dereferenced function pointers work). *)
  and parse_postfix tokens =
    let left = parse_primary tokens in
    let rec loop acc =
      match Tok_stream.peek tokens with
      | T.OpenParen ->
          let _ = Tok_stream.take_token tokens in
          let args =
            if Tok_stream.peek tokens = T.CloseParen then []
            else parse_argument_list tokens
          in
          expect T.CloseParen tokens;
          loop (Ast.FunCall { f = acc; args })
      | T.DoublePlus ->
          let _ = Tok_stream.take_token tokens in
          loop (Ast.PostIncr acc)
      | T.DoubleHyphen ->
          let _ = Tok_stream.take_token tokens in
          loop (Ast.PostDecr acc)
      | T.OpenBracket ->
          let _ = Tok_stream.take_token tokens in
          let index = parse_exp 0 tokens in
          expect T.CloseBracket tokens;
          loop (Ast.Deref (Ast.Binary (Ast.Add, acc, index)))
      | T.Dot ->
          let _ = Tok_stream.take_token tokens in
          let member = parse_id tokens in
          loop (Ast.Dot (acc, member))
      | T.Arrow ->
          let _ = Tok_stream.take_token tokens in
          let member = parse_id tokens in
          loop (Ast.Dot (Ast.Deref acc, member))
      | _ -> acc
    in
    loop left

  (* <factor> ::= <postfix> | "++" <factor> | "--" <factor> | <unop> <factor>
     | "&" <factor> | "*" <factor> | "sizeof" ... | "(" <type-name> ")" <factor> *)
  and parse_factor tokens =
    match Tok_stream.peek tokens with
    | T.DoublePlus ->
        let _ = Tok_stream.take_token tokens in
        Ast.PreIncr (parse_factor tokens)
    | T.DoubleHyphen ->
        let _ = Tok_stream.take_token tokens in
        Ast.PreDecr (parse_factor tokens)
    | T.Tilde | T.Hyphen | T.Bang | T.Plus ->
        let opera = parse_unop tokens in
        let inner_exp = parse_factor tokens in
        Ast.Unary (opera, inner_exp)
    | T.Ampersand ->
        let _ = Tok_stream.take_token tokens in
        Ast.AddrOf (parse_factor tokens)
    | T.Star ->
        let _ = Tok_stream.take_token tokens in
        Ast.Deref (parse_factor tokens)
    | T.KWSizeof ->
        let _ = Tok_stream.take_token tokens in
        let type_form =
          match Tok_stream.npeek 2 tokens with
          | [ T.OpenParen; spec ] when is_type_specifier spec -> true
          | _ -> false
        in
        if type_form then begin
          let _ = Tok_stream.take_token tokens in
          let t = parse_type_name tokens in
          expect T.CloseParen tokens;
          Ast.SizeOfType t
        end
        else Ast.SizeOfExp (parse_factor tokens)
    | T.OpenParen -> (
        match Tok_stream.npeek 2 tokens with
        | [ T.OpenParen; spec ] when is_type_specifier spec ->
            let _ = Tok_stream.take_token tokens in
            let t = parse_type_name tokens in
            expect T.CloseParen tokens;
            Ast.Cast (t, parse_factor tokens)
        | _ -> parse_postfix tokens)
    | _ -> parse_postfix tokens

  and parse_argument_list tokens =
    let arg = parse_exp 0 tokens in
    if Tok_stream.peek tokens = T.Comma then
      let _ = Tok_stream.take_token tokens in
      arg :: parse_argument_list tokens
    else [ arg ]

  and parse_conditional_middle tokens =
    let _ = expect T.QuestionMark tokens in
    let exp = parse_exp 0 tokens in
    let _ = expect T.Colon tokens in
    exp

  and parse_exp min_prec tokens =
    let initial_factor = parse_factor tokens in
    let next_token = Tok_stream.peek tokens in
    let rec parse_exp_loop left next =
      match get_precedence next with
      | Some prec when prec >= min_prec ->
          let result =
            (* right association *)
            if next = T.EqualSign then
              let _ = Tok_stream.take_token tokens in
              let right = parse_exp prec tokens in
              Ast.Assignment (left, right)
            else if next = T.QuestionMark then
              let middle = parse_conditional_middle tokens in
              let right = parse_exp prec tokens in
              Ast.Conditional
                { condition = left; then_result = middle; else_result = right }
            else if is_compound_assignment next then
              let operator = parse_comop tokens in
              let right = parse_exp prec tokens in
              Ast.CompoundAssign (operator, left, right)
            (* left association *)
            else
              let operator = parse_binop tokens in
              let right = parse_exp (prec + 1) tokens in
              Ast.Binary (operator, left, right)
          in
          parse_exp_loop result (Tok_stream.peek tokens)
      | _ -> left
    in
    parse_exp_loop initial_factor next_token

  and parse_optional_exp delimit tokens =
    if Tok_stream.peek tokens = delimit then
      let _ = Tok_stream.take_token tokens in
      None
    else
      let e = parse_exp 0 tokens in
      let _ = expect delimit tokens in
      Some e

  (* <initializer> ::= <exp> | "{" [ <initializer> {"," <initializer>} ] "}" *)
  and parse_initializer tokens =
    if Tok_stream.peek tokens = T.OpenBrace then begin
      let _ = Tok_stream.take_token tokens in
      let inits = parse_initializer_list tokens in
      expect T.CloseBrace tokens;
      Ast.CompoundInit inits
    end
    else Ast.SingleInit (parse_exp 0 tokens)

  and parse_initializer_list tokens =
    if Tok_stream.peek tokens = T.CloseBrace then []
    else
      let init = parse_initializer tokens in
      if Tok_stream.peek tokens = T.Comma then
        let _ = Tok_stream.take_token tokens in
        init :: parse_initializer_list tokens
      else [ init ]

  (* <declaration> ::= { <specifier> } [ <declarator> ] ( <block> | ";" )
     A struct/enum definition may have no declarator. A typedef declaration
     registers its name as a type alias. *)
  and parse_declaration tokens =
    let specifiers = parse_specifier_list tokens in
    let base_t, storage_class = parse_type_and_storage_class specifiers in
    if Tok_stream.peek tokens = T.Semicolon then begin
      match base_t with
      | Types.Structure tag ->
          let _ = Tok_stream.take_token tokens in
          let members =
            match Hashtbl.find_opt Types.struct_table tag with
            | Some def ->
                List.map
                  (fun m -> (m.Types.member_name, m.Types.member_type))
                  def.Types.members
            | None -> []
          in
          Ast.StructDecl (tag, members)
      | _ -> (
          match
            List.find_opt
              (function EnumSpec _ -> true | _ -> false)
              specifiers
          with
          | Some (EnumSpec (tag, true)) ->
              let _ = Tok_stream.take_token tokens in
              Ast.EnumDecl tag
          | _ ->
              raise_error ~pos:(Tok_stream.position tokens)
                ~expected:(Name "a declarator") ~actual:T.Semicolon)
    end
    else
      let decl = parse_declarator tokens in
      let name_opt, t, fun_params = process_declarator decl base_t in
      let name =
        match name_opt with
        | Some n -> n
        | None ->
            raise_error ~pos:(Tok_stream.position tokens)
              ~expected:(Name "a declarator") ~actual:(Tok_stream.peek tokens)
      in
      if storage_class = Some Ast.Typedef then begin
        register_typedef name t;
        expect T.Semicolon tokens;
        Ast.TypedefDecl (name, t)
      end
      else
        match t with
        | Types.FunType { ret_type; _ } ->
            declare_ordinary_name name;
            let params =
              match fun_params with Some p -> p | None -> []
            in
            (* parameters and the body share the function's scope *)
            push_scope ();
            List.iter
              (fun (n, _) ->
                match n with Some pn -> declare_ordinary_name pn | None -> ())
              params;
            let has_body = Tok_stream.peek tokens <> T.Semicolon in
            let params =
              List.map
                (fun (n, pt) ->
                  match n with
                  | Some pn -> (pn, pt)
                  | None ->
                      if has_body then
                        raise
                          (ParserError "Unnamed parameter in function definition")
                      else (Unique_ids.make_named_temporary "param", pt))
                params
            in
            let body =
              if Tok_stream.peek tokens = T.Semicolon then begin
                let _ = Tok_stream.take_token tokens in
                None
              end
              else Some (Ast.Block (parse_block_body tokens))
            in
            pop_scope ();
            Ast.FunDecl { name; ret_type; storage_class; params; body }
        | _ ->
            if t = Types.Void then raise (ParserError "Variable of type void");
            declare_ordinary_name name;
            let init =
              if Tok_stream.peek tokens = T.EqualSign then begin
                let _ = Tok_stream.take_token tokens in
                Some (parse_initializer tokens)
              end
              else None
            in
            expect T.Semicolon tokens;
            Ast.VarDecl { name; t; storage_class; init }

  (* <for-init> ::= <variable-declaration> | [ <exp> ] ";" *)
  and parse_for_init tokens =
    if is_specifier (Tok_stream.peek tokens) then
      match parse_declaration tokens with
      | Ast.VarDecl vd -> Ast.InitDecl vd
      | _ ->
          raise
            (ParserError
               "Found a function declaration in a for loop initialzer.")
    else
      let opt_e = parse_optional_exp T.Semicolon tokens in
      Ast.InitExp opt_e

  and parse_statement tokens =
    match Tok_stream.peek tokens with
    | T.KWReturn ->
        let _ = expect T.KWReturn tokens in
        if Tok_stream.peek tokens = T.Semicolon then begin
          let _ = Tok_stream.take_token tokens in
          Ast.Return None
        end
        else begin
          let return_val = parse_exp 0 tokens in
          let _ = expect T.Semicolon tokens in
          Ast.Return (Some return_val)
        end
    | T.Semicolon ->
        let _ = Tok_stream.take_token tokens in
        Ast.Null
    | T.KWIf ->
        let _ = Tok_stream.take_token tokens in
        let _ = expect T.OpenParen tokens in
        let condition = parse_exp 0 tokens in
        let _ = expect T.CloseParen tokens in
        let then_clause = parse_statement tokens in
        let else_clause =
          if Tok_stream.peek tokens = T.KWElse then
            let _ = Tok_stream.take_token tokens in
            Some (parse_statement tokens)
          else None
        in
        Ast.If { condition; then_clause; else_clause }
    | T.OpenBrace -> Ast.Compound (parse_block tokens)
    | T.KWBreak ->
        let _ = Tok_stream.take_token tokens in
        let _ = expect T.Semicolon tokens in
        Ast.Break ""
    | T.KWContinue ->
        let _ = Tok_stream.take_token tokens in
        let _ = expect T.Semicolon tokens in
        Ast.Continue ""
    | T.KWWhile ->
        let _ = Tok_stream.take_token tokens in
        let _ = expect T.OpenParen tokens in
        let condition = parse_exp 0 tokens in
        let _ = expect T.CloseParen tokens in
        let body = parse_statement tokens in
        Ast.While { condition; body; id = "" }
    | T.KWDo ->
        let _ = Tok_stream.take_token tokens in
        let body = parse_statement tokens in
        let _ = expect T.KWWhile tokens in
        let _ = expect T.OpenParen tokens in
        let condition = parse_exp 0 tokens in
        let _ = expect T.CloseParen tokens in
        let _ = expect T.Semicolon tokens in
        Ast.DoWhile { body; condition; id = "" }
    | T.KWFor ->
        let _ = Tok_stream.take_token tokens in
        let _ = expect T.OpenParen tokens in
        let init = parse_for_init tokens in
        let condition = parse_optional_exp T.Semicolon tokens in
        let post = parse_optional_exp T.CloseParen tokens in
        let body = parse_statement tokens in
        Ast.For { init; condition; post; body; id = "" }
    | T.KWGoto ->
        let _ = Tok_stream.take_token tokens in
        let target = parse_id tokens in
        let _ = expect T.Semicolon tokens in
        Ast.Goto target
    | T.KWSwitch ->
        let _ = Tok_stream.take_token tokens in
        let _ = expect T.OpenParen tokens in
        let condition = parse_exp 0 tokens in
        let _ = expect T.CloseParen tokens in
        let body = parse_statement tokens in
        Ast.Switch { condition; body; id = ""; cases = []; default = None }
    | T.KWCase ->
        let _ = Tok_stream.take_token tokens in
        let value = parse_exp 0 tokens in
        let _ = expect T.Colon tokens in
        let body = parse_statement tokens in
        Ast.Case (value, body)
    | T.KWDefault ->
        let _ = Tok_stream.take_token tokens in
        let _ = expect T.Colon tokens in
        Ast.Default (parse_statement tokens)
    | _ -> (
        match Tok_stream.npeek 2 tokens with
        | [ T.Identifier name; T.Colon ] ->
            let _ = Tok_stream.take_token tokens in
            let _ = Tok_stream.take_token tokens in
            Ast.Label (name, parse_statement tokens)
        | _ ->
            let exp = parse_exp 0 tokens in
            let _ = expect T.Semicolon tokens in
            Ast.Expression exp)

  and parse_block_item tokens =
    if is_specifier (Tok_stream.peek tokens) then
      Ast.D (parse_declaration tokens)
    else Ast.S (parse_statement tokens)

  (* Parse "{ { <block-item> } }" without introducing a scope; the caller
     manages the scope (a function body shares its scope with the parameters). *)
  and parse_block_body tokens =
    let _ = expect T.OpenBrace tokens in
    let rec parse_block_item_loop () =
      if Tok_stream.peek tokens = T.CloseBrace then []
      else
        let next_block_item = parse_block_item tokens in
        next_block_item :: parse_block_item_loop ()
    in
    let items = parse_block_item_loop () in
    let _ = expect T.CloseBrace tokens in
    items

  and parse_block tokens =
    push_scope ();
    let items = parse_block_body tokens in
    pop_scope ();
    Ast.Block items

  (* <program> ::= { <declaration> } *)
  let parse_program tokens =
    reset_env ();
    let rec parse_decl_loop () =
      if Tok_stream.is_empty tokens then []
      else
        let next_decl = parse_declaration tokens in
        next_decl :: parse_decl_loop ()
    in
    let fun_decls = parse_decl_loop () in
    Ast.Program fun_decls
end

let parser tokens =
  let token_stream = Tok_stream.of_list tokens in
  try Private.parse_program token_stream
  with Tok_stream.End_of_stream ->
    let pos = Tok_stream.next_position token_stream in
    raise
      (ParserError
         (Format.asprintf "%aUnexpected end of file" Private.pp_pos pos))
