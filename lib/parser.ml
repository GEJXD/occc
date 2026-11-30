open Ast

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

  let error_at pos msg =
    raise (ParserError (Format.asprintf "%a%s" pp_pos pos msg))

  (* remove next token and verify it's what we expected. if not, raise an
     error *)
  let expect expected tokens =
    let actual = Tok_stream.take_token tokens in
    if actual <> expected then
      raise_error
        ~pos:(Tok_stream.position tokens)
        ~expected:(Tok expected) ~actual
    else ()

  (* <identifier> ::= ? An identifier token ? *)
  let parse_id tokens =
    match Tok_stream.take_token tokens with
    | T.Identifier x -> x
    | other ->
        raise_error
          ~pos:(Tok_stream.position tokens)
          ~expected:(Name "an identifier") ~actual:other

  (* ---- typedef / enumeration-constant environment ---- Both live in the
     ordinary-identifier namespace and obey block scope. The parser consults
     them to tell type names from variables (the "lexer hack") and to fold
     enumeration constants into integer literals. Each scope frame records undo
     actions so bindings are restored when a block exits. File scope is the
     empty stack. Reset at the start of every parse. *)
  let typedefs : (string, Types.t * int) Hashtbl.t = Hashtbl.create 8
  let enum_consts : (string, Int64.t * int) Hashtbl.t = Hashtbl.create 8
  let scope_stack : (unit -> unit) list list ref = ref []

  (* Types of ordinary identifiers declared so far. This lets constant
     expressions in array bounds and enumerators evaluate [sizeof x] without
     needing the semantic-analysis symbol table. *)
  let var_types : (string, Types.t) Hashtbl.t = Hashtbl.create 16

  (* C tags (struct/union/enum) live in their own namespace and obey block
     scope. Keys stored in [Types.t] are unique internal names, so an inner
     [struct S] cannot change the layout of an outer one. *)
  type tag_kind = Struct_tag | Enum_tag
  type tag_binding = { key : string; kind : tag_kind; mutable defined : bool }

  let tag_scopes : (string, tag_binding) Hashtbl.t list ref =
    ref [ Hashtbl.create 8 ]

  let reset_env () =
    Hashtbl.reset typedefs;
    Hashtbl.reset enum_consts;
    Hashtbl.reset var_types;
    scope_stack := [];
    tag_scopes := [ Hashtbl.create 8 ]

  let current_depth () = List.length !scope_stack
  let current_tag_scope () = List.hd !tag_scopes

  let push_scope () =
    scope_stack := [] :: !scope_stack;
    tag_scopes := Hashtbl.create 8 :: !tag_scopes

  let pop_scope () =
    (match !scope_stack with
    | frame :: rest ->
        List.iter (fun undo -> undo ()) (List.rev frame);
        scope_stack := rest
    | [] -> ());
    match !tag_scopes with
    | _ :: (_ :: _ as rest) -> tag_scopes := rest
    | _ -> ()

  let push_undo undo =
    match !scope_stack with
    | frame :: rest -> scope_stack := (undo :: frame) :: rest
    | [] -> ()

  let lookup_tag name =
    List.find_map (fun frame -> Hashtbl.find_opt frame name) !tag_scopes

  let current_tag name = Hashtbl.find_opt (current_tag_scope ()) name

  let register_tag_binding name binding =
    Hashtbl.replace (current_tag_scope ()) name binding

  let new_tag_key (ctx : Context.t) kind name =
    let prefix =
      match kind with Struct_tag -> "struct." | Enum_tag -> "enum."
    in
    let key = Unique_ids.make_named_temporary ctx.ids (prefix ^ name) in
    Types.register_tag_name ctx.types key name;
    key

  let create_tag_binding ctx kind name =
    let binding = { key = new_tag_key ctx kind name; kind; defined = false } in
    register_tag_binding name binding;
    binding

  (* A standalone `struct S;` declaration introduces the tag into the current
     scope even when an outer tag with the same spelling is visible. A plain
     `struct S *p;` reference, by contrast, keeps using the outer tag. *)
  let ensure_current_struct_tag (ctx : Context.t) key =
    let name = Types.tag_display ctx.types key in
    match current_tag name with
    | Some binding ->
        if binding.kind <> Struct_tag then
          raise
            (ParserError
               ("tag '" ^ name ^ "' was previously declared as an enum"))
        else binding.key
    | None -> (create_tag_binding ctx Struct_tag name).key

  let register_var_type name t =
    let previous = Hashtbl.find_opt var_types name in
    (match !scope_stack with
    | _ :: _ ->
        push_undo (fun () ->
            match previous with
            | Some p -> Hashtbl.replace var_types name p
            | None -> Hashtbl.remove var_types name)
    | [] -> ());
    Hashtbl.replace var_types name t

  (* Best-effort type inference for [sizeof] operands in constant expressions
     evaluated by the parser. It deliberately returns [None] when unsure; the
     later type checker remains the authority for the whole expression. *)
  let rec type_of_exp (ctx : Context.t) (e : Ast.exp) =
    match e.it with
    | Ast.Constant (_, t) -> Some t
    | Ast.Cast (t, _) -> Some t
    | Ast.StringLiteral s ->
        Some (Types.Array (Types.Char, String.length s + 1))
    | Ast.Var name -> Hashtbl.find_opt var_types name
    | Ast.AddrOf e -> Option.map (fun t -> Types.Pointer t) (type_of_exp ctx e)
    | Ast.Deref e -> (
        match type_of_exp ctx e with
        | Some (Types.Pointer t) -> Some t
        | _ -> None)
    | Ast.Dot (e, member) -> (
        match type_of_exp ctx e with
        | Some (Types.Structure tag) -> (
            match Types.get_struct_opt ctx.types tag with
            | None -> None
            | Some def ->
                List.find_opt
                  (fun m -> m.Types.member_name = member)
                  def.Types.members
                |> Option.map (fun m -> m.Types.member_type))
        | _ -> None)
    | Ast.SizeOfType _ | Ast.SizeOfExp _ -> Some Types.ULong
    | Ast.Unary (Ast.Not, _) -> Some Types.Int
    | Ast.Unary (_, e) -> Option.map Types.promote (type_of_exp ctx e)
    | Ast.Binary (op, e1, e2) -> (
        if op = Ast.And || op = Ast.Or then Some Types.Int
        else if Const_eval.is_comparison op then Some Types.Int
        else if Const_eval.is_shift op then
          Option.map Types.promote (type_of_exp ctx e1)
        else
          match (type_of_exp ctx e1, type_of_exp ctx e2) with
          | Some t1, Some t2 -> (
              match (op, t1, t2) with
              | Ast.Subtract, Types.Pointer _, Types.Pointer _ ->
                  Some Types.Long
              | (Ast.Add | Ast.Subtract), Types.Pointer p, _ ->
                  Some (Types.Pointer p)
              | Ast.Add, _, Types.Pointer p -> Some (Types.Pointer p)
              | _ when Types.is_integer t1 && Types.is_integer t2 ->
                  Some (Types.common_type ctx.types t1 t2)
              | _ -> None)
          | _ -> None)
    | Ast.Assignment (lhs, _) | Ast.CompoundAssign (_, lhs, _) ->
        type_of_exp ctx lhs
    | Ast.Conditional { then_result; else_result; _ } -> (
        match (type_of_exp ctx then_result, type_of_exp ctx else_result) with
        | Some (Types.Pointer _ as t1), Some (Types.Pointer _ as t2) ->
            if t1 = t2 then Some t1 else None
        | Some (Types.Pointer _ as t), Some _ -> Some t
        | Some _, Some (Types.Pointer _ as t) -> Some t
        | Some t1, Some t2 when Types.is_integer t1 && Types.is_integer t2 ->
            Some (Types.common_type ctx.types t1 t2)
        | _ -> None)
    | Ast.FunCall { f; _ } -> (
        match type_of_exp ctx f with
        | Some (Types.FunType { ret_type; _ })
        | Some (Types.Pointer (Types.FunType { ret_type; _ })) ->
            Some ret_type
        | _ -> None)
    | Ast.PreIncr e | Ast.PreDecr e | Ast.PostIncr e | Ast.PostDecr e ->
        type_of_exp ctx e
    | Ast.Comma (_, e2) -> type_of_exp ctx e2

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
     (signed unsigned, char int, ...). Fixed-width names are complete
     types. *)
  let type_of_specifiers type_specs =
    match type_specs with
    | [ StructSpec t ] -> t
    | [ TypedefSpec t ] -> t
    | [ EnumSpec _ ] -> Types.Int
    | [ TSpec (T.FixedWidthType (_, t)) ] -> t
    | [ TSpec T.KWVoid ] -> Types.Void
    | _ -> (
        if List.exists is_resolved_spec type_specs then
          raise (ParserError "Invalid type specifier");
        let toks =
          List.map (function TSpec t -> t | _ -> assert false) type_specs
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
          toks = [] || n_int > 1 || n_long > 2 || n_short > 1 || n_unsigned > 1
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
        | 0, 2, 0, 0 -> Types.LLong
        | 0, 2, 0, 1 -> Types.ULLong
        | _ -> raise (ParserError "Invalid type specifier"))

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
    | T.Comma -> Some 0
    | _ -> None

  let parse_int tokens =
    let loc = Tok_stream.next_position tokens in
    match Tok_stream.take_token tokens with
    | T.Constant (v, t) -> { it = Ast.Constant (v, t); loc }
    | other ->
        raise_error
          ~pos:(Tok_stream.position tokens)
          ~expected:(Name "a constant") ~actual:other

  (* <unop> ::= "-" | "+" | "~" | "!" *)
  let parse_unop tokens =
    match Tok_stream.take_token tokens with
    | T.Tilde -> Ast.Complement
    | T.Hyphen -> Ast.Negate
    | T.Bang -> Ast.Not
    | T.Plus -> Ast.Plus
    | other ->
        raise_error
          ~pos:(Tok_stream.position tokens)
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
        raise_error
          ~pos:(Tok_stream.position tokens)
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
        raise_error
          ~pos:(Tok_stream.position tokens)
          ~expected:(Name "a compound operator") ~actual:other

  let is_compound_assignment = function
    | T.PlusEqual | T.HyphenEqual | T.StarEqual | T.SlashEqual | T.PercentEqual
    | T.AmpersandEqual | T.PipeEqual | T.CaretEqual | T.LeftShiftEqual
    | T.RightShiftEqual ->
        true
    | _ -> false

  (* ---- declarators ---- A declarator is parsed into a tree, then
     [process_declarator] folds it into a type wrapped around the base
     (specifier) type, extracting the declared name. Pointer prefixes wrap the
     base; array/function suffixes derive from it; parentheses are transparent.
     This handles arbitrary combinations such as function pointers and pointers
     to arrays. *)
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

  (* Returns (name, type, innermost-function params). The third component is the
     parameter list of the function being declared when the result type is a
     function type; it is the innermost function declarator on the spine. *)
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
            (ParserError
               "Function returning an array or function is not allowed");
        let params = List.map (fun (n, t) -> (n, decay_param t)) params in
        let derived =
          Types.FunType { param_types = List.map snd params; ret_type = base_t }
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
  let rec parse_specifier (ctx : Context.t) tokens =
    let tok = Tok_stream.peek tokens in
    if tok = T.KWStruct then StructSpec (parse_struct_specifier ctx tokens)
    else if tok = T.KWEnum then begin
      let tag, has_body = parse_enum_specifier ctx tokens in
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
        raise_error
          ~pos:(Tok_stream.position tokens)
          ~expected:(Name "a type or storage-class specifier") ~actual:spec

  and parse_specifier_list ctx tokens =
    let spec = parse_specifier ctx tokens in
    let rec loop acc has_type =
      let tok = Tok_stream.peek tokens in
      (* A typedef name denotes a complete type, so it can only act as a
         specifier when no type specifier precedes it; otherwise it is the
         declarator's name (e.g. the T in `typedef long T;`). *)
      if is_specifier tok && not (is_typedef_name tok && has_type) then
        let s = parse_specifier ctx tokens in
        let has_type' =
          has_type || match s with TSpec t -> is_type_specifier t | _ -> true
        in
        loop (s :: acc) has_type'
      else List.rev acc
    in
    loop [ spec ] (match spec with TSpec t -> is_type_specifier t | _ -> true)

  and parse_type_specifier_list ctx tokens =
    let spec = parse_specifier ctx tokens in
    (match spec with
    | StructSpec _ | TypedefSpec _ | EnumSpec _ -> ()
    | TSpec t ->
        if not (is_type_specifier t) then
          raise_error
            ~pos:(Tok_stream.position tokens)
            ~expected:(Name "a type specifier") ~actual:t);
    let rec loop acc has_type =
      let tok = Tok_stream.peek tokens in
      if is_type_specifier tok && not (is_typedef_name tok && has_type) then
        let s = parse_specifier ctx tokens in
        let has_type' =
          has_type || match s with TSpec t -> is_type_specifier t | _ -> true
        in
        loop (s :: acc) has_type'
      else List.rev acc
    in
    loop [ spec ] (match spec with TSpec t -> is_type_specifier t | _ -> true)

  (* "struct" <tag> [ "{" { <member> } "}" ]. Tags are scoped: an inner
     definition gets a fresh internal key and can never mutate the layout of an
     outer struct with the same source name. A body is laid out immediately so
     later sizeof / array dimensions can use it. *)
  and parse_struct_specifier ctx tokens =
    let tag_pos = Tok_stream.position tokens in
    let _ = Tok_stream.take_token tokens in
    (* struct *)
    let tag = parse_id tokens in
    let has_body = Tok_stream.peek tokens = T.OpenBrace in
    let binding =
      match (has_body, current_tag tag) with
      | true, Some binding ->
          if binding.kind <> Struct_tag then
            error_at tag_pos
              ("tag '" ^ tag ^ "' was previously declared as an enum")
          else if binding.defined then
            error_at tag_pos ("redefinition of struct '" ^ tag ^ "'")
          else binding
      | true, None -> create_tag_binding ctx Struct_tag tag
      | false, Some binding ->
          if binding.kind <> Struct_tag then
            error_at tag_pos
              ("tag '" ^ tag ^ "' was previously declared as an enum")
          else binding
      | false, None -> (
          match lookup_tag tag with
          | Some binding ->
              if binding.kind <> Struct_tag then
                error_at tag_pos
                  ("tag '" ^ tag ^ "' was previously declared as an enum")
              else binding
          | None -> create_tag_binding ctx Struct_tag tag)
    in
    if has_body then begin
      let _ = Tok_stream.take_token tokens in
      (* { *)
      let members = parse_struct_members ctx tokens in
      expect T.CloseBrace tokens;
      Types.define_struct ctx.types binding.key members;
      binding.defined <- true;
      Types.Structure binding.key
    end
    else Types.Structure binding.key

  and parse_struct_members ctx tokens =
    let seen = Hashtbl.create 8 in
    let rec loop acc =
      if Tok_stream.peek tokens = T.CloseBrace then List.rev acc
      else
        let members = parse_member ctx tokens in
        List.iter
          (fun (name, _) ->
            if Hashtbl.mem seen name then
              raise (ParserError ("duplicate member '" ^ name ^ "' in struct"))
            else Hashtbl.replace seen name ())
          members;
        loop (List.rev_append members acc)
    in
    loop []

  and parse_member ctx tokens =
    let decl_pos = Tok_stream.position tokens in
    let specs = parse_specifier_list ctx tokens in
    let base_t, storage_class = parse_type_and_storage_class specs in
    if storage_class <> None then
      error_at decl_pos "Storage class not allowed on a struct member";
    let rec loop acc =
      let decl = parse_declarator ctx tokens in
      let name_opt, t, _ = process_declarator decl base_t in
      let name =
        match name_opt with
        | Some n -> n
        | None -> error_at decl_pos "Struct member must have a name"
      in
      if Types.is_funtype t then
        error_at decl_pos "Struct member cannot have a function type";
      (match t with
      | Types.Array (_, -1) ->
          error_at decl_pos "Flexible array members are not supported"
      | _ when not (Types.is_complete ctx.types t) ->
          error_at decl_pos
            ("Struct member has an incomplete type: "
            ^ Types.to_string ctx.types t)
      | _ -> ());
      let acc = (name, t) :: acc in
      if Tok_stream.peek tokens = T.Comma then begin
        let _ = Tok_stream.take_token tokens in
        loop acc
      end
      else begin
        expect T.Semicolon tokens;
        List.rev acc
      end
    in
    loop []

  (* "enum" [tag] [ "{" <enumerator> {"," <enumerator>} "}" ]. Tags obey block
     scope; enumerator constants remain in the ordinary namespace. A defining
     declaration hides an outer tag of the same name. *)
  and parse_enum_specifier ctx tokens =
    let tag_pos = Tok_stream.position tokens in
    let _ = Tok_stream.take_token tokens in
    (* enum *)
    let tag =
      match Tok_stream.peek tokens with
      | T.Identifier _ -> Some (parse_id tokens)
      | _ -> None
    in
    if Tok_stream.peek tokens = T.OpenBrace then begin
      let _ = Tok_stream.take_token tokens in
      let binding =
        match tag with
        | None -> None
        | Some tag -> (
            match current_tag tag with
            | Some binding ->
                if binding.kind <> Enum_tag then
                  error_at tag_pos
                    ("tag '" ^ tag ^ "' was previously declared as a struct")
                else if binding.defined then
                  error_at tag_pos ("redefinition of enum '" ^ tag ^ "'")
                else Some binding
            | None -> Some (create_tag_binding ctx Enum_tag tag))
      in
      parse_enumerator_list ctx tokens;
      expect T.CloseBrace tokens;
      (match binding with
      | Some binding ->
          Types.define_enum ctx.types binding.key;
          binding.defined <- true
      | None -> ());
      (Option.map (fun b -> b.key) binding, true)
    end
    else
      match tag with
      | None -> error_at tag_pos "Enum specifier requires a tag or a body"
      | Some tag -> (
          let check binding =
            if binding.kind <> Enum_tag then
              error_at tag_pos
                ("tag '" ^ tag ^ "' was previously declared as a struct")
            else if not binding.defined then
              error_at tag_pos ("Incomplete enum type '" ^ tag ^ "'")
            else Some binding.key
          in
          match current_tag tag with
          | Some binding -> (check binding, false)
          | None -> (
              match lookup_tag tag with
              | Some binding -> (check binding, false)
              | None -> error_at tag_pos ("Incomplete enum type '" ^ tag ^ "'"))
          )

  and parse_enumerator_list ctx tokens =
    let rec loop next_value =
      let name = parse_id tokens in
      let value =
        if Tok_stream.peek tokens = T.EqualSign then begin
          let _ = Tok_stream.take_token tokens in
          let e = parse_exp ctx 1 tokens in
          match Const_eval.eval ~type_of:(type_of_exp ctx) ctx.types e with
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
        if Tok_stream.peek tokens <> T.CloseBrace then loop (Int64.add value 1L)
      end
    in
    loop 0L

  and parse_type_name ctx tokens =
    let base_t = type_of_specifiers (parse_type_specifier_list ctx tokens) in
    let decl = parse_declarator ctx tokens in
    let name_opt, t, _ = process_declarator decl base_t in
    if name_opt <> None then
      raise (ParserError "Type name cannot declare an identifier");
    t

  (* <declarator> ::= "*" <declarator> | <direct-declarator> *)
  and parse_declarator ctx tokens =
    if Tok_stream.peek tokens = T.Star then begin
      let _ = Tok_stream.take_token tokens in
      DPointer (parse_declarator ctx tokens)
    end
    else parse_direct_declarator ctx tokens

  and parse_direct_declarator ctx tokens =
    let base =
      match Tok_stream.peek tokens with
      | T.OpenParen ->
          let _ = Tok_stream.take_token tokens in
          let inner = parse_declarator ctx tokens in
          expect T.CloseParen tokens;
          DParen inner
      | T.Identifier _ -> DIdent (parse_id tokens)
      | _ -> DAbstract
    in
    let seen_array = ref false in
    parse_declarator_suffixes ctx base seen_array tokens

  (* <direct-declarator> ::= ... { "(" <param-list> ")" | "[" [const] "]" } *)
  and parse_declarator_suffixes ctx decl seen_array tokens =
    match Tok_stream.peek tokens with
    | T.OpenParen ->
        let _ = Tok_stream.take_token tokens in
        let params = parse_param_list ctx tokens in
        expect T.CloseParen tokens;
        parse_declarator_suffixes ctx (DFun (decl, params)) seen_array tokens
    | T.OpenBracket ->
        let _ = Tok_stream.take_token tokens in
        let size = parse_array_size ctx tokens in
        if size = -1 && !seen_array then
          raise (ParserError "Only the first array dimension may be omitted");
        seen_array := true;
        expect T.CloseBracket tokens;
        parse_declarator_suffixes ctx (DArray (decl, size)) seen_array tokens
    | _ -> decl

  (* An array dimension: a positive constant expression, or omitted (-1). *)
  and parse_array_size ctx tokens =
    if Tok_stream.peek tokens = T.CloseBracket then -1
    else
      let e = parse_exp ctx 1 tokens in
      match Const_eval.eval ~type_of:(type_of_exp ctx) ctx.types e with
      | Some (v, _) ->
          if v < 0L then raise (ParserError "Array size must not be negative");
          if v = 0L then raise (ParserError "Array size must be positive");
          if Int64.compare v (Int64.of_int max_int) > 0 then
            raise (ParserError "Array size is too large");
          Int64.to_int v
      | None -> raise (ParserError "Array size is not a constant expression")

  (* <param-list> ::= "void" | <specifiers> <declarator> {"," <specifiers>
     <declarator> }. Parameters may be abstract (unnamed); array/function
     parameters are adjusted to pointers during processing. *)
  and parse_param_list ctx tokens =
    if Tok_stream.npeek 2 tokens = [ T.KWVoid; T.CloseParen ] then
      let _ = Tok_stream.take_token tokens in
      []
    else
      let rec param_loop () =
        let base_t =
          type_of_specifiers (parse_type_specifier_list ctx tokens)
        in
        let decl = parse_declarator ctx tokens in
        let n, t, _ = process_declarator decl base_t in
        if Tok_stream.peek tokens = T.Comma then
          let _ = Tok_stream.take_token tokens in
          (n, t) :: param_loop ()
        else [ (n, t) ]
      in
      param_loop ()

  (* <primary> ::= <int> | <string> | <identifier> | "(" <exp> ")" *)
  and parse_primary ctx tokens =
    let loc = Tok_stream.next_position tokens in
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
        { it = Ast.StringLiteral (concat s); loc }
    | T.Identifier _ ->
        let id = parse_id tokens in
        if Hashtbl.mem enum_consts id then
          {
            it = Ast.Constant (fst (Hashtbl.find enum_consts id), Types.Int);
            loc;
          }
        else { it = Ast.Var id; loc }
    | T.OpenParen ->
        let _ = Tok_stream.take_token tokens in
        let expr = parse_exp ctx 0 tokens in
        expect T.CloseParen tokens;
        expr
    | other ->
        raise_error
          ~pos:(Tok_stream.next_position tokens)
          ~expected:(Name "a primary expression") ~actual:other

  (* <postfix> ::= <primary> { "++" | "--" | "[" <exp> "]" | "." <id> | "->"
     <id> | "(" [args] ")" }. Subscript desugars to deref(a + i); arrow to
     deref(p).x; a call applies to any postfix expression (so both f(x) and
     dereferenced function pointers work). *)
  and parse_postfix ctx tokens =
    let left = parse_primary ctx tokens in
    let loc = left.loc in
    let rec loop acc =
      match Tok_stream.peek tokens with
      | T.OpenParen ->
          let _ = Tok_stream.take_token tokens in
          let args =
            if Tok_stream.peek tokens = T.CloseParen then []
            else parse_argument_list ctx tokens
          in
          expect T.CloseParen tokens;
          loop { it = Ast.FunCall { f = acc; args }; loc }
      | T.DoublePlus ->
          let _ = Tok_stream.take_token tokens in
          loop { it = Ast.PostIncr acc; loc }
      | T.DoubleHyphen ->
          let _ = Tok_stream.take_token tokens in
          loop { it = Ast.PostDecr acc; loc }
      | T.OpenBracket ->
          let _ = Tok_stream.take_token tokens in
          let index = parse_exp ctx 0 tokens in
          expect T.CloseBracket tokens;
          let sum = { it = Ast.Binary (Ast.Add, acc, index); loc } in
          loop { it = Ast.Deref sum; loc }
      | T.Dot ->
          let _ = Tok_stream.take_token tokens in
          let member = parse_id tokens in
          loop { it = Ast.Dot (acc, member); loc }
      | T.Arrow ->
          let _ = Tok_stream.take_token tokens in
          let member = parse_id tokens in
          loop { it = Ast.Dot ({ it = Ast.Deref acc; loc }, member); loc }
      | _ -> acc
    in
    loop left

  (* <factor> ::= <postfix> | "++" <factor> | "--" <factor> | <unop> <factor> |
     "&" <factor> | "*" <factor> | "sizeof" ... | "(" <type-name> ")"
     <factor> *)
  and parse_factor ctx tokens =
    let loc = Tok_stream.next_position tokens in
    match Tok_stream.peek tokens with
    | T.DoublePlus ->
        let _ = Tok_stream.take_token tokens in
        { it = Ast.PreIncr (parse_factor ctx tokens); loc }
    | T.DoubleHyphen ->
        let _ = Tok_stream.take_token tokens in
        { it = Ast.PreDecr (parse_factor ctx tokens); loc }
    | T.Tilde | T.Hyphen | T.Bang | T.Plus ->
        let opera = parse_unop tokens in
        let inner_exp = parse_factor ctx tokens in
        { it = Ast.Unary (opera, inner_exp); loc }
    | T.Ampersand ->
        let _ = Tok_stream.take_token tokens in
        { it = Ast.AddrOf (parse_factor ctx tokens); loc }
    | T.Star ->
        let _ = Tok_stream.take_token tokens in
        { it = Ast.Deref (parse_factor ctx tokens); loc }
    | T.KWSizeof ->
        let _ = Tok_stream.take_token tokens in
        let type_form =
          match Tok_stream.npeek 2 tokens with
          | [ T.OpenParen; spec ] when is_type_specifier spec -> true
          | _ -> false
        in
        if type_form then begin
          let _ = Tok_stream.take_token tokens in
          let t = parse_type_name ctx tokens in
          expect T.CloseParen tokens;
          { it = Ast.SizeOfType t; loc }
        end
        else { it = Ast.SizeOfExp (parse_factor ctx tokens); loc }
    | T.OpenParen -> (
        match Tok_stream.npeek 2 tokens with
        | [ T.OpenParen; spec ] when is_type_specifier spec ->
            let _ = Tok_stream.take_token tokens in
            let t = parse_type_name ctx tokens in
            expect T.CloseParen tokens;
            { it = Ast.Cast (t, parse_factor ctx tokens); loc }
        | _ -> parse_postfix ctx tokens)
    | _ -> parse_postfix ctx tokens

  and parse_argument_list ctx tokens =
    let arg = parse_exp ctx 1 tokens in
    if Tok_stream.peek tokens = T.Comma then
      let _ = Tok_stream.take_token tokens in
      arg :: parse_argument_list ctx tokens
    else [ arg ]

  and parse_conditional_middle ctx tokens =
    let _ = expect T.QuestionMark tokens in
    let exp = parse_exp ctx 0 tokens in
    let _ = expect T.Colon tokens in
    exp

  and parse_exp ctx min_prec tokens =
    let initial_factor = parse_factor ctx tokens in
    let next_token = Tok_stream.peek tokens in
    let rec parse_exp_loop left next =
      match get_precedence next with
      | Some prec when prec >= min_prec ->
          let result =
            (* right association *)
            if next = T.EqualSign then
              let _ = Tok_stream.take_token tokens in
              let right = parse_exp ctx prec tokens in
              { it = Ast.Assignment (left, right); loc = left.loc }
            else if next = T.QuestionMark then
              let middle = parse_conditional_middle ctx tokens in
              let right = parse_exp ctx prec tokens in
              {
                it =
                  Ast.Conditional
                    {
                      condition = left;
                      then_result = middle;
                      else_result = right;
                    };
                loc = left.loc;
              }
            else if is_compound_assignment next then
              let operator = parse_comop tokens in
              let right = parse_exp ctx prec tokens in
              {
                it = Ast.CompoundAssign (operator, left, right);
                loc = left.loc;
              }
            else if next = T.Comma then
              let _ = Tok_stream.take_token tokens in
              let right = parse_exp ctx (prec + 1) tokens in
              { it = Ast.Comma (left, right); loc = left.loc }
            (* left association *)
            else
              let operator = parse_binop tokens in
              let right = parse_exp ctx (prec + 1) tokens in
              { it = Ast.Binary (operator, left, right); loc = left.loc }
          in
          parse_exp_loop result (Tok_stream.peek tokens)
      | _ -> left
    in
    parse_exp_loop initial_factor next_token

  and parse_optional_exp ctx delimit tokens =
    if Tok_stream.peek tokens = delimit then
      let _ = Tok_stream.take_token tokens in
      None
    else
      let e = parse_exp ctx 0 tokens in
      let _ = expect delimit tokens in
      Some e

  (* <initializer> ::= <exp> | "{" [ <initializer> {"," <initializer>} ] "}" *)
  and parse_initializer ctx tokens =
    if Tok_stream.peek tokens = T.OpenBrace then begin
      let _ = Tok_stream.take_token tokens in
      let inits = parse_initializer_list ctx tokens in
      expect T.CloseBrace tokens;
      Ast.CompoundInit inits
    end
    else Ast.SingleInit (parse_exp ctx 1 tokens)

  and parse_initializer_list ctx tokens =
    if Tok_stream.peek tokens = T.CloseBrace then []
    else
      let init = parse_initializer ctx tokens in
      if Tok_stream.peek tokens = T.Comma then
        let _ = Tok_stream.take_token tokens in
        init :: parse_initializer_list ctx tokens
      else [ init ]

  (* Best effort parser-side inference for `T a[] = ...`, used only to answer
     later `sizeof a` in array bounds/enumerators. Semantic analysis still
     computes the authoritative type. *)
  and infer_parser_array_type t init =
    match (t, init) with
    | ( Types.Array (Types.Char, -1),
        Some (Ast.SingleInit { it = Ast.StringLiteral s; _ }) ) ->
        Types.Array (Types.Char, String.length s + 1)
    | Types.Array (elem, -1), Some (Ast.CompoundInit inits) ->
        let aggregate_elem =
          match elem with
          | Types.Array _ | Types.Structure _ -> true
          | _ -> false
        in
        let all_braced =
          List.for_all
            (function Ast.CompoundInit _ -> true | _ -> false)
            inits
        in
        if (not aggregate_elem) || all_braced then
          Types.Array (elem, List.length inits)
        else t
    | _ -> t

  (* <declaration> ::= { <specifier> } [ <declarator> ] ( <block> | ";" ) A
     struct/enum definition may have no declarator. A typedef declaration
     registers its name as a type alias. *)
  and parse_declaration ctx tokens =
    let loc = Tok_stream.next_position tokens in
    let specifiers = parse_specifier_list ctx tokens in
    let base_t, storage_class = parse_type_and_storage_class specifiers in
    if Tok_stream.peek tokens = T.Semicolon then
      [
        (match base_t with
        | Types.Structure tag ->
            let _ = Tok_stream.take_token tokens in
            let has_struct_specifier =
              List.exists
                (function StructSpec _ -> true | _ -> false)
                specifiers
            in
            let tag =
              if has_struct_specifier then ensure_current_struct_tag ctx tag
              else tag
            in
            let members =
              match Types.get_struct_opt ctx.types tag with
              | Some def ->
                  List.map
                    (fun m -> (m.Types.member_name, m.Types.member_type))
                    def.Types.members
              | None -> []
            in
            { it = Ast.StructDecl (tag, members); loc }
        | _ -> (
            match
              List.find_opt
                (function EnumSpec _ -> true | _ -> false)
                specifiers
            with
            | Some (EnumSpec (tag, true)) ->
                let _ = Tok_stream.take_token tokens in
                { it = Ast.EnumDecl tag; loc }
            | _ ->
                raise_error
                  ~pos:(Tok_stream.position tokens)
                  ~expected:(Name "a declarator") ~actual:T.Semicolon));
      ]
    else
      (* One specifier list may introduce several declarators separated by
         commas: `int a, *p, b[3];`. Each declarator derives its own type from
         the base type and may carry its own initializer. *)
      let rec loop acc =
        let dloc = Tok_stream.next_position tokens in
        let decl = parse_declarator ctx tokens in
        let name_opt, t, fun_params = process_declarator decl base_t in
        let name =
          match name_opt with
          | Some n -> n
          | None ->
              raise_error
                ~pos:(Tok_stream.position tokens)
                ~expected:(Name "a declarator") ~actual:(Tok_stream.peek tokens)
        in
        if storage_class = Some Ast.Typedef then begin
          register_typedef name t;
          let d = { it = Ast.TypedefDecl (name, t); loc = dloc } in
          if Tok_stream.peek tokens = T.Comma then begin
            let _ = Tok_stream.take_token tokens in
            loop (d :: acc)
          end
          else begin
            expect T.Semicolon tokens;
            List.rev (d :: acc)
          end
        end
        else
          match t with
          | Types.FunType { ret_type; _ } ->
              declare_ordinary_name name;
              register_var_type name t;
              let params = match fun_params with Some p -> p | None -> [] in
              push_scope ();
              List.iter
                (fun (n, pt) ->
                  match n with
                  | Some pn ->
                      declare_ordinary_name pn;
                      register_var_type pn pt
                  | None -> ())
                params;
              let is_definition = Tok_stream.peek tokens = T.OpenBrace in
              let params =
                List.map
                  (fun (n, pt) ->
                    match n with
                    | Some pn -> (pn, pt)
                    | None ->
                        if is_definition then
                          raise
                            (ParserError
                               "Unnamed parameter in function definition")
                        else (Unique_ids.make_named_temporary ctx.ids "param", pt))
                  params
              in
              if is_definition then begin
                if acc <> [] then
                  raise
                    (ParserError
                       "Function definition cannot follow a comma in a declaration");
                let body = Some (Ast.Block (parse_block_body ctx tokens)) in
                pop_scope ();
                List.rev
                  ({
                     it =
                       Ast.FunDecl
                         { name; ret_type; storage_class; params; body; loc = dloc };
                     loc = dloc;
                   }
                  :: acc)
              end
              else begin
                pop_scope ();
                let d =
                  {
                    it =
                      Ast.FunDecl
                        { name; ret_type; storage_class; params; body = None; loc = dloc };
                    loc = dloc;
                  }
                in
                if Tok_stream.peek tokens = T.Comma then begin
                  let _ = Tok_stream.take_token tokens in
                  loop (d :: acc)
                end
                else begin
                  expect T.Semicolon tokens;
                  List.rev (d :: acc)
                end
              end
          | _ ->
              if t = Types.Void then raise (ParserError "Variable of type void");
              declare_ordinary_name name;
              let init =
                if Tok_stream.peek tokens = T.EqualSign then begin
                  let _ = Tok_stream.take_token tokens in
                  Some (parse_initializer ctx tokens)
                end
                else None
              in
              register_var_type name (infer_parser_array_type t init);
              let d =
                { it = Ast.VarDecl { name; t; storage_class; init; loc = dloc }; loc = dloc }
              in
              if Tok_stream.peek tokens = T.Comma then begin
                let _ = Tok_stream.take_token tokens in
                loop (d :: acc)
              end
              else begin
                expect T.Semicolon tokens;
                List.rev (d :: acc)
              end
      in
      loop []

  (* <for-init> ::= <variable-declaration> | [ <exp> ] ";" *)
  and parse_for_init ctx tokens =
    if is_specifier (Tok_stream.peek tokens) then
      let decls = parse_declaration ctx tokens in
      let vds =
        List.map
          (fun d ->
            match d.it with
            | Ast.VarDecl vd -> vd
            | _ ->
                raise
                  (ParserError
                     "Found a function declaration in a for loop initializer."))
          decls
      in
      Ast.InitDecl vds
    else
      let opt_e = parse_optional_exp ctx T.Semicolon tokens in
      Ast.InitExp opt_e

  and parse_statement ctx tokens =
    let loc = Tok_stream.next_position tokens in
    match Tok_stream.peek tokens with
    | T.KWReturn ->
        let _ = expect T.KWReturn tokens in
        if Tok_stream.peek tokens = T.Semicolon then begin
          let _ = Tok_stream.take_token tokens in
          { it = Ast.Return None; loc }
        end
        else begin
          let return_val = parse_exp ctx 0 tokens in
          let _ = expect T.Semicolon tokens in
          { it = Ast.Return (Some return_val); loc }
        end
    | T.Semicolon ->
        let _ = Tok_stream.take_token tokens in
        { it = Ast.Null; loc }
    | T.KWIf ->
        let _ = Tok_stream.take_token tokens in
        let _ = expect T.OpenParen tokens in
        let condition = parse_exp ctx 0 tokens in
        let _ = expect T.CloseParen tokens in
        let then_clause = parse_statement ctx tokens in
        let else_clause =
          if Tok_stream.peek tokens = T.KWElse then
            let _ = Tok_stream.take_token tokens in
            Some (parse_statement ctx tokens)
          else None
        in
        { it = Ast.If { condition; then_clause; else_clause }; loc }
    | T.OpenBrace -> { it = Ast.Compound (parse_block ctx tokens); loc }
    | T.KWBreak ->
        let _ = Tok_stream.take_token tokens in
        let _ = expect T.Semicolon tokens in
        { it = Ast.Break ""; loc }
    | T.KWContinue ->
        let _ = Tok_stream.take_token tokens in
        let _ = expect T.Semicolon tokens in
        { it = Ast.Continue ""; loc }
    | T.KWWhile ->
        let _ = Tok_stream.take_token tokens in
        let _ = expect T.OpenParen tokens in
        let condition = parse_exp ctx 0 tokens in
        let _ = expect T.CloseParen tokens in
        let body = parse_statement ctx tokens in
        { it = Ast.While { condition; body; id = "" }; loc }
    | T.KWDo ->
        let _ = Tok_stream.take_token tokens in
        let body = parse_statement ctx tokens in
        let _ = expect T.KWWhile tokens in
        let _ = expect T.OpenParen tokens in
        let condition = parse_exp ctx 0 tokens in
        let _ = expect T.CloseParen tokens in
        let _ = expect T.Semicolon tokens in
        { it = Ast.DoWhile { body; condition; id = "" }; loc }
    | T.KWFor ->
        let _ = Tok_stream.take_token tokens in
        let _ = expect T.OpenParen tokens in
        (* the for-init declaration is in scope for condition, post and body *)
        push_scope ();
        let init = parse_for_init ctx tokens in
        let condition = parse_optional_exp ctx T.Semicolon tokens in
        let post = parse_optional_exp ctx T.CloseParen tokens in
        let body = parse_statement ctx tokens in
        pop_scope ();
        { it = Ast.For { init; condition; post; body; id = "" }; loc }
    | T.KWGoto ->
        let _ = Tok_stream.take_token tokens in
        let target = parse_id tokens in
        let _ = expect T.Semicolon tokens in
        { it = Ast.Goto target; loc }
    | T.KWSwitch ->
        let _ = Tok_stream.take_token tokens in
        let _ = expect T.OpenParen tokens in
        let condition = parse_exp ctx 0 tokens in
        let _ = expect T.CloseParen tokens in
        let body = parse_statement ctx tokens in
        {
          it =
            Ast.Switch { condition; body; id = ""; cases = []; default = None };
          loc;
        }
    | T.KWCase ->
        let _ = Tok_stream.take_token tokens in
        let value = parse_exp ctx 0 tokens in
        let _ = expect T.Colon tokens in
        let body = parse_statement ctx tokens in
        { it = Ast.Case (value, body); loc }
    | T.KWDefault ->
        let _ = Tok_stream.take_token tokens in
        let _ = expect T.Colon tokens in
        { it = Ast.Default (parse_statement ctx tokens); loc }
    | _ -> (
        match Tok_stream.npeek 2 tokens with
        | [ T.Identifier name; T.Colon ] ->
            let _ = Tok_stream.take_token tokens in
            let _ = Tok_stream.take_token tokens in
            { it = Ast.Label (name, parse_statement ctx tokens); loc }
        | _ ->
            let exp = parse_exp ctx 0 tokens in
            let _ = expect T.Semicolon tokens in
            { it = Ast.Expression exp; loc })

  and parse_block_item ctx tokens =
    if is_specifier (Tok_stream.peek tokens) then
      List.map (fun d -> Ast.D d) (parse_declaration ctx tokens)
    else [ Ast.S (parse_statement ctx tokens) ]

  (* Parse "{ { <block-item> } }" without introducing a scope; the caller
     manages the scope (a function body shares its scope with the
     parameters). *)
  and parse_block_body ctx tokens =
    let _ = expect T.OpenBrace tokens in
    let rec parse_block_item_loop () =
      if Tok_stream.peek tokens = T.CloseBrace then []
      else
        let items = parse_block_item ctx tokens in
        items @ parse_block_item_loop ()
    in
    let items = parse_block_item_loop () in
    let _ = expect T.CloseBrace tokens in
    items

  and parse_block ctx tokens =
    push_scope ();
    let items = parse_block_body ctx tokens in
    pop_scope ();
    Ast.Block items

  (* <program> ::= { <declaration> } *)
  let parse_program ctx tokens =
    reset_env ();
    let rec parse_decl_loop () =
      if Tok_stream.is_empty tokens then []
      else
        let ds = parse_declaration ctx tokens in
        ds @ parse_decl_loop ()
    in
    let fun_decls = parse_decl_loop () in
    Ast.Program fun_decls
end

let parser (ctx : Context.t) tokens =
  let token_stream = Tok_stream.of_list tokens in
  try Private.parse_program ctx token_stream
  with Tok_stream.End_of_stream ->
    let pos = Tok_stream.next_position token_stream in
    raise
      (ParserError
         (Format.asprintf "%aUnexpected end of file" Private.pp_pos pos))
