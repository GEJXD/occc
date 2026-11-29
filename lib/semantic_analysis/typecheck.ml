open Ast

let is_pointer = function Types.Pointer _ -> true | _ -> false
let is_null_constant = function Constant (0L, _) -> true | _ -> false

let check_nonvoid t =
  if t = Types.Void then failwith "Use of void value"

let pointee = function
  | Types.Pointer t -> t
  | _ -> failwith "Internal error: not a pointer type"

let check_integer_operand t =
  match t with
  | Types.Pointer _ | Types.Array _ | Types.Structure _ | Types.Void
  | Types.FunType _ ->
      failwith "Invalid operand: expected an integer type"
  | _ -> ()

(* Scalars are integers and pointers; aggregates/void/functions are not valid
   operands of arithmetic or conditions. *)
let check_scalar_operand t =
  match t with
  | Types.Array _ | Types.Structure _ | Types.Void | Types.FunType _ ->
      failwith "Invalid operand: expected a scalar type"
  | _ -> ()

let struct_member tag member =
  let def = Hashtbl.find Types.struct_table tag in
  List.find_opt
    (fun m -> m.Types.member_name = member)
    def.Types.members

let rec is_incomplete = function
  | Types.Array (_, -1) -> true
  | Types.Array (elem, _) -> is_incomplete elem
  | _ -> false

(* Type of an expression, computed from its structure (including integer
   promotions). Independent of the Cast nodes inserted below, so it works
   both during checking and on the annotated AST in later passes. *)
(* The function type denoted by a call target: a function designator has a
   function type directly; a function pointer points at one. *)
let fun_type_of t =
  match t with
  | Types.FunType _ -> t
  | Types.Pointer ft when Types.is_funtype ft -> ft
  | _ -> failwith "Called object is not a function or function pointer"

let rec get_type = function
  | Constant (_, t) -> t
  | Cast (t, _) -> t
  | StringLiteral s -> Types.Array (Types.Char, String.length s + 1)
  | Var v -> (Symbols.get v).t
  | AddrOf e -> Types.Pointer (get_type e)
  | Deref e -> (
      match get_type e with
      | Types.Pointer t -> t
      | _ -> failwith "Dereference of non-pointer")
  | Dot (e, member) -> (
      match get_type e with
      | Types.Structure tag -> (
          match struct_member tag member with
          | Some m -> m.Types.member_type
          | None -> failwith ("Struct has no member named " ^ member))
      | _ -> failwith "Member access on a non-struct value")
  | SizeOfType _ | SizeOfExp _ -> Types.ULong
  | Unary (Not, _) -> Types.Int
  | Unary (_, e) -> Types.promote (get_type e)
  | Binary (op, e1, e2) ->
      if op = And || op = Or then Types.Int
      else if Const_eval.is_comparison op then Types.Int
      else if Const_eval.is_shift op then Types.promote (get_type e1)
      else
        let t1 = get_type e1 and t2 = get_type e2 in
        (match (op, t1, t2) with
        | Subtract, Types.Pointer _, Types.Pointer _ -> Types.Long
        | (Add | Subtract), Types.Pointer p, _ -> Types.Pointer p
        | Add, _, Types.Pointer p -> Types.Pointer p
        | _ -> Types.common_type t1 t2)
  | Assignment (lhs, _) -> get_type lhs
  | CompoundAssign (_, lhs, _) -> get_type lhs
  | Conditional { then_result; else_result; _ } -> (
      let t1 = get_type then_result and t2 = get_type else_result in
      match (t1, t2) with
      | Types.Pointer _, _ -> t1
      | _, Types.Pointer _ -> t2
      | _ -> Types.common_type t1 t2)
  | FunCall { f; _ } ->
      (match fun_type_of (get_type f) with
      | Types.FunType { ret_type; _ } -> ret_type
      | _ -> failwith "Called object is not a function")
  | PreIncr e | PreDecr e | PostIncr e | PostDecr e -> get_type e

(* Array-to-pointer decay: an array used as a value becomes a pointer to its
   first element. Represented as a cast to the element pointer; tacky_gen
   lowers it to the array's address. sizeof and address-of do NOT decay. *)
let decay e =
  match get_type e with
  | Types.Array (elem, _) -> Cast (Types.Pointer elem, e)
  (* a function designator used as a value decays to its address *)
  | Types.FunType _ -> AddrOf e
  | _ -> e

(* Insert a conversion unless the expression already has the target type.
   Implicit pointer conversions: between pointer types freely, from integer
   only for the null pointer constant; pointer to integer needs a cast. *)
let convert_to e t =
  let e = decay e in
  let et = get_type e in
  check_nonvoid et;
  if et = t then e
  else
    match (t, et) with
    | Types.Pointer pt, Types.Pointer pet ->
        (* object pointers convert freely; function pointers only to the same
           function type, and never to/from object pointers, implicitly *)
        if (Types.is_funtype pt || Types.is_funtype pet) && pt <> pet then
          failwith "Incompatible function pointer types"
        else Cast (t, e)
    | Types.Pointer _, _ ->
        if is_null_constant e then Cast (t, e)
        else failwith "Implicit conversion from integer to pointer"
    | _, Types.Pointer _ ->
        failwith "Implicit conversion from pointer to integer"
    | _, Types.Array _ -> failwith "Cannot convert to an array type"
    | _, Types.Structure _ -> failwith "Incompatible struct types"
    | _ -> Cast (t, e)

(* Integer promotion: char- and short-sized operands become int. *)
let promote_exp e = convert_to e (Types.promote (get_type e))

(* Return statements convert to the enclosing function's return type. *)
let current_ret_type = ref Types.Int

let rec typecheck_exp = function
  | Constant _ as c -> c
  | Cast (t, e) ->
      (* explicit casts may convert freely between integers and pointers *)
      let e = typecheck_exp e in
      let et = get_type e in
      if et = Types.Void || t = Types.Void then
        failwith "Cast involving void";
      if Types.is_aggregate t then failwith "Cast to an aggregate type";
      if Types.is_aggregate et then
        (match (et, t) with
        | Types.Array (elem, _), Types.Pointer elem' when elem = elem' -> ()
        | _ -> failwith "Cast from an aggregate type");
      Cast (t, e)
  | StringLiteral s ->
      (* lower to a private static char array holding the bytes and a NUL *)
      let name = Unique_ids.make_label "string" in
      let t = Types.Array (Types.Char, String.length s + 1) in
      let pieces =
        List.init (String.length s)
          (fun i -> Types.InitValue (Int64.of_int (Char.code s.[i]), Types.Char))
        @ [ Types.InitValue (0L, Types.Char) ]
      in
      Symbols.add_static_var name ~t ~init:(Symbols.AggregateInit pieces)
        ~global:false;
      Var name
  | Var v -> Var v
  | AddrOf e ->
      let e = typecheck_exp e in
      (match e with
      | Var _ | Deref _ | Dot _ -> ()
      | _ -> failwith "Address-of requires an lvalue");
      AddrOf e
  | Deref e ->
      let e = typecheck_exp e in
      if not (is_pointer (get_type e)) then
        failwith "Dereference of non-pointer";
      Deref e
  | Dot (e, member) ->
      let e = typecheck_exp e in
      (match get_type e with
      | Types.Structure tag ->
          if struct_member tag member = None then
            failwith ("Struct has no member named " ^ member);
          Dot (e, member)
      | _ -> failwith "Member access on a non-struct value")
  | SizeOfType Types.Void -> failwith "sizeof void"
  | SizeOfType t when Types.is_funtype t -> failwith "sizeof a function type"
  | SizeOfType t -> Constant (Int64.of_int (Types.size t), Types.ULong)
  | SizeOfExp e ->
      let e = typecheck_exp e in
      let t = get_type e in
      if t = Types.Void then failwith "sizeof void expression";
      if Types.is_funtype t then failwith "sizeof a function";
      Constant (Int64.of_int (Types.size t), Types.ULong)
  | FunCall { f; args } ->
      let f = typecheck_exp f in
      let param_types =
        match fun_type_of (get_type f) with
        | Types.FunType { param_types; _ } -> param_types
        | _ -> failwith "Called object is not a function"
      in
      if List.length args <> List.length param_types then
        failwith "Function called with wrong number of arguments";
      let args =
        List.map2 (fun a t -> convert_to (typecheck_exp a) t) args param_types
      in
      FunCall { f; args }
  | Unary (Not, inner) -> Unary (Not, typecheck_cond inner)
  | Unary (op, inner) ->
      let inner = typecheck_exp inner in
      check_integer_operand (get_type inner);
      Unary (op, promote_exp inner)
  | PreIncr e -> PreIncr (check_modifiable e)
  | PreDecr e -> PreDecr (check_modifiable e)
  | PostIncr e -> PostIncr (check_modifiable e)
  | PostDecr e -> PostDecr (check_modifiable e)
  | Binary (op, e1, e2) ->
      let e1 = decay (typecheck_exp e1) and e2 = decay (typecheck_exp e2) in
      let t1 = get_type e1 and t2 = get_type e2 in
      check_nonvoid t1;
      check_nonvoid t2;
      check_scalar_operand t1;
      check_scalar_operand t2;
      if op = And || op = Or then Binary (op, e1, e2)
      else if Const_eval.is_shift op then begin
        if is_pointer t1 then failwith "Shift of a pointer";
        Binary (op, promote_exp e1, e2)
      end
      else if Const_eval.is_comparison op then
        match (t1, t2) with
        | Types.Pointer _, Types.Pointer _ -> Binary (op, e1, convert_to e2 t1)
        | Types.Pointer _, _ when is_null_constant e2 ->
            Binary (op, e1, convert_to e2 t1)
        | _, Types.Pointer _ when is_null_constant e1 ->
            Binary (op, convert_to e1 t2, e2)
        | Types.Pointer _, _ | _, Types.Pointer _ ->
            failwith "Comparison between pointer and integer"
        | _ ->
            let t = Types.common_type t1 t2 in
            Binary (op, convert_to e1 t, convert_to e2 t)
      else if op = Add || op = Subtract then
        match (t1, t2) with
        | Types.Pointer p1, Types.Pointer p2 ->
            if op = Add then failwith "Cannot add two pointers";
            if p1 <> p2 then
              failwith "Pointer difference requires compatible pointer types";
            if Types.is_funtype p1 then
              failwith "Arithmetic on function pointers";
            if p1 = Types.Void then failwith "Pointer arithmetic on void*";
            Binary (Subtract, e1, e2)
        | Types.Pointer p, _ ->
            if Types.is_funtype p then
              failwith "Arithmetic on function pointers";
            if p = Types.Void then failwith "Pointer arithmetic on void*";
            check_integer_operand t2;
            Binary (op, e1, convert_to e2 Types.Long)
        | _, Types.Pointer p ->
            if op = Subtract then
              failwith "Cannot subtract a pointer from an integer";
            if Types.is_funtype p then
              failwith "Arithmetic on function pointers";
            if p = Types.Void then failwith "Pointer arithmetic on void*";
            check_integer_operand t1;
            Binary (Add, convert_to e1 Types.Long, e2)
        | _ ->
            let t = Types.common_type t1 t2 in
            Binary (op, convert_to e1 t, convert_to e2 t)
      else begin
        if is_pointer t1 || is_pointer t2 then
          failwith "Invalid operands to binary operator";
        let t = Types.common_type t1 t2 in
        Binary (op, convert_to e1 t, convert_to e2 t)
      end
  | Assignment (lhs, rhs) ->
      let lhs = typecheck_exp lhs and rhs = typecheck_exp rhs in
      let lt = get_type lhs in
      if Types.is_array lt then failwith "Array is not assignable";
      if Types.is_funtype lt then failwith "Function is not assignable";
      Assignment (lhs, convert_to rhs lt)
  | CompoundAssign (op, lhs, rhs) ->
      let lhs = typecheck_exp lhs and rhs = typecheck_exp rhs in
      let lt = get_type lhs in
      check_scalar_operand lt;
      if is_pointer lt then begin
        match op with
        | AddAssign | SubtractAssign ->
            if Types.is_funtype (pointee lt) then
              failwith "Arithmetic on function pointers";
            if pointee lt = Types.Void then
              failwith "Pointer arithmetic on void*";
            check_integer_operand (get_type rhs);
            CompoundAssign (op, lhs, convert_to rhs Types.Long)
        | _ -> failwith "Invalid compound assignment on pointer"
      end
      else
        (* integer conversions happen at lowering: promote, compute at the
           common type, convert the result back to the left operand's type *)
        CompoundAssign (op, lhs, rhs)
  | Conditional { condition; then_result; else_result } ->
      let condition = typecheck_exp condition in
      let then_result = decay (typecheck_exp then_result)
      and else_result = decay (typecheck_exp else_result) in
      let t1 = get_type then_result and t2 = get_type else_result in
      check_nonvoid t1;
      check_nonvoid t2;
      check_scalar_operand t1;
      check_scalar_operand t2;
      let t =
        match (t1, t2) with
        | Types.Pointer _, Types.Pointer _ ->
            if t1 = t2 then t1
            else failwith "Incompatible pointer types in conditional"
        | Types.Pointer _, _ when is_null_constant else_result -> t1
        | _, Types.Pointer _ when is_null_constant then_result -> t2
        | Types.Pointer _, _ | _, Types.Pointer _ ->
            failwith "Incompatible operands in conditional"
        | _ -> Types.common_type t1 t2
      in
      Conditional
        {
          condition;
          then_result = convert_to then_result t;
          else_result = convert_to else_result t;
        }

(* conditions are evaluated for truth; only scalars qualify *)
and typecheck_cond e =
  let e = decay (typecheck_exp e) in
  check_scalar_operand (get_type e);
  e

and check_modifiable e =
  let e = typecheck_exp e in
  check_scalar_operand (get_type e);
  e

let rec typecheck_block (Block blk) = Block (List.map typecheck_block_item blk)

and typecheck_block_item = function
  | S s -> S (typecheck_statement s)
  | D d -> D (typecheck_local_decl d)

and typecheck_statement = function
  | Return None ->
      if !current_ret_type <> Types.Void then
        failwith "return without a value in non-void function";
      Return None
  | Return (Some e) ->
      if !current_ret_type = Types.Void then
        failwith "return with a value in void function";
      Return (Some (convert_to (typecheck_exp e) !current_ret_type))
  | Expression e -> Expression (typecheck_exp e)
  | If { condition; then_clause; else_clause } ->
      If
        {
          condition = typecheck_cond condition;
          then_clause = typecheck_statement then_clause;
          else_clause = Option.map typecheck_statement else_clause;
        }
  | Compound blk -> Compound (typecheck_block blk)
  | While { condition; body; id } ->
      While
        { condition = typecheck_cond condition; body = typecheck_statement body; id }
  | DoWhile { body; condition; id } ->
      DoWhile
        { body = typecheck_statement body; condition = typecheck_cond condition; id }
  | For { init; condition; post; body; id } ->
      let init =
        match init with
        | InitDecl { storage_class = Some _; _ } ->
            failwith
              "Storage class not permitted on declaration in for loop header"
        | InitDecl d -> InitDecl (typecheck_local_var_decl d)
        | InitExp e -> InitExp (Option.map typecheck_exp e)
      in
      For
        {
          init;
          condition = Option.map typecheck_cond condition;
          post = Option.map typecheck_exp post;
          body = typecheck_statement body;
          id;
        }
  | Label (name, s) -> Label (name, typecheck_statement s)
  | Goto _ as s -> s
  | Switch sw ->
      let condition = typecheck_exp sw.condition in
      (* the controlling expression is promoted; case labels convert to that
         type, so check duplicates after conversion *)
      let ct = Types.promote (get_type condition) in
      if is_pointer ct || ct = Types.Void then
        failwith "Switch condition must have integer type";
      let seen = Hashtbl.create 8 in
      List.iter
        (fun (v, _) ->
          let v = Types.normalize ct v in
          if Hashtbl.mem seen v then
            failwith (Printf.sprintf "Duplicate case value %Ld" v);
          Hashtbl.replace seen v ())
        sw.cases;
      Switch
        {
          sw with
          condition = convert_to condition ct;
          body = typecheck_statement sw.body;
        }
  | Case _ | Default _ ->
      failwith "Internal error: case/default label outside switch"
  | (Null | Break _ | Continue _) as s -> s

and typecheck_local_decl = function
  | VarDecl vd -> VarDecl (typecheck_local_var_decl vd)
  | FunDecl fd -> FunDecl (typecheck_fn_decl fd)
  | StructDecl _ as d -> d
  | TypedefDecl _ as d -> d
  | EnumDecl _ as d -> d

(* ---- Initializer checking ----
   [consume_init] initializes one object of type [t] from a stream of
   initializers, returning the typed initializer and the unconsumed rest.
   Aggregates with their own braces consume exactly that list; without braces
   they consume sub-objects from the enclosing (flat) stream — brace elision. *)
and consume_init t stream =
  if Types.is_aggregate t then
    match stream with
    | CompoundInit inits :: rest -> (CompoundInit (fill_aggregate t inits), rest)
    | SingleInit (StringLiteral s) :: rest
      when match t with Types.Array (Types.Char, _) -> true | _ -> false ->
        (string_init t s, rest)
    | SingleInit e :: rest when Types.is_structure t && get_type e = t ->
        (SingleInit (convert_to (typecheck_exp e) t), rest)
    | _ ->
        let filled, rest = consume_flat t stream in
        (CompoundInit filled, rest)
  else
    match stream with
    | SingleInit e :: rest ->
        (SingleInit (convert_to (typecheck_exp e) t), rest)
    | CompoundInit inits :: rest -> (
        match consume_init t inits with
        | init, [] -> (init, rest)
        | _ -> failwith "Excess initializers for scalar")
    | [] -> (SingleInit (Constant (0L, t)), [])

and string_init t s =
  let len = String.length s + 1 in
  let n = match t with Types.Array (_, n) -> n | _ -> -1 in
  if n >= 0 && n < len then
    failwith "String literal too long for char array";
  let bytes = List.init (String.length s) (fun i -> Char.code s.[i]) @ [ 0 ] in
  let inits =
    List.map
      (fun c -> SingleInit (Constant (Int64.of_int c, Types.Char)))
      bytes
  in
  let inits =
    if n > len then
      inits @ List.init (n - len) (fun _ -> SingleInit (Constant (0L, Types.Char)))
    else inits
  in
  CompoundInit inits

and fill_aggregate t inits =
  match t with
  | Types.Array (elem, n) ->
      let rec go i stream acc =
        if n >= 0 && i >= n then begin
          if stream <> [] then failwith "Excess elements in array initializer";
          List.rev acc
        end
        else if n < 0 && stream = [] then List.rev acc
        else
          let init, rest = consume_init elem stream in
          go (i + 1) rest (init :: acc)
      in
      go 0 inits []
  | Types.Structure tag ->
      let members = (Hashtbl.find Types.struct_table tag).Types.members in
      let rec go ms stream acc =
        match ms with
        | [] ->
            if stream <> [] then failwith "Excess elements in struct initializer";
            List.rev acc
        | m :: rest_m ->
            let init, rest_s = consume_init m.Types.member_type stream in
            go rest_m rest_s (init :: acc)
      in
      go members inits []
  | _ -> failwith "Internal error: fill_aggregate on a scalar"

and consume_flat t stream =
  match t with
  | Types.Array (elem, n) ->
      let rec go i stream acc =
        if n >= 0 && i >= n then (List.rev acc, stream)
        else
          match stream with
          | [] -> (List.rev acc, [])
          | _ ->
              let init, rest = consume_init elem stream in
              go (i + 1) rest (init :: acc)
      in
      go 0 stream []
  | Types.Structure tag ->
      let members = (Hashtbl.find Types.struct_table tag).Types.members in
      let rec go ms stream acc =
        match ms with
        | [] -> (List.rev acc, stream)
        | m :: rest_m ->
            let init, rest_s = consume_init m.Types.member_type stream in
            go rest_m rest_s (init :: acc)
      in
      go members stream []
  | _ -> failwith "Internal error: consume_flat on a scalar"

and infer_array_size t typed =
  match (t, typed) with
  | Types.Array (elem, -1), CompoundInit inits ->
      Types.Array (elem, List.length inits)
  | _ -> t

and typecheck_initializer t init =
  let typed, rest = consume_init t [ init ] in
  if rest <> [] then failwith "Excess initializers";
  let t = infer_array_size t typed in
  (typed, t)

(* Flatten a typed initializer into static pieces (values, zero padding,
   addresses) in layout order, for static / file-scope objects. *)
and static_layout t typed =
  match (t, typed) with
  | Types.Array _, CompoundInit inits ->
      let elem = match t with Types.Array (e, _) -> e | _ -> assert false in
      List.concat_map (static_layout elem) inits
  | Types.Structure tag, CompoundInit inits ->
      let def = Hashtbl.find Types.struct_table tag in
      let rec go offset ms inits =
        match (ms, inits) with
        | [], [] ->
            if offset < def.Types.struct_size then
              [ Types.InitZero (def.Types.struct_size - offset) ]
            else []
        | m :: rest_m, init :: rest_i ->
            let pad =
              if m.Types.member_offset > offset then
                [ Types.InitZero (m.Types.member_offset - offset) ]
              else []
            in
            let sub = static_layout m.Types.member_type init in
            pad @ sub
            @ go
                (m.Types.member_offset + Types.size m.Types.member_type)
                rest_m rest_i
        | _ -> failwith "Internal error: struct initializer mismatch"
      in
      go 0 def.Types.members inits
  | _, SingleInit e -> (
      match address_constant e with
      | Some name -> [ Types.InitAddr name ]
      | None -> (
          match Const_eval.eval e with
          | Some (v, _) -> [ Types.InitValue (Types.normalize t v, t) ]
          | None -> failwith "Non-constant initializer for static object"))
  | _ -> failwith "Internal error: static_layout mismatch"

(* A static initializer may hold the address of a static object, a function,
   or the decayed address of a string literal / array. *)
and address_constant e =
  let rec go = function
    | AddrOf (Var name) -> Some name
    | Cast (Types.Pointer _, Var name)
      when Types.is_array (get_type (Var name))
           || Types.is_funtype (get_type (Var name)) ->
        Some name
    | Cast (_, e) -> go e
    | _ -> None
  in
  match go e with
  | Some name -> (
      match Symbols.get_opt name with
      | Some { attrs = StaticAttr _ | FunAttr _; _ } -> Some name
      | _ -> None)
  | _ -> None

and scalar_static_init t typed =
  match typed with
  | SingleInit e -> (
      match address_constant e with
      | Some name -> Symbols.AggregateInit [ Types.InitAddr name ]
      | None -> (
          match Const_eval.eval e with
          | Some (v, _) -> Symbols.Initial (Types.normalize t v)
          | None -> failwith "Non-constant initializer for static object"))
  | _ -> failwith "Internal error: scalar initializer expected"

and typecheck_local_var_decl ({ name; t; init; storage_class } as vd) =
  match storage_class with
  | Some Extern ->
      if Option.is_some init then
        failwith "initializer on local extern declaration";
      (match Symbols.get_opt name with
      | Some { t = prev_t; _ } -> (
          match prev_t with
          | FunType _ -> failwith "Function redeclared as variable"
          | _ ->
              if prev_t <> t then
                failwith ("Conflicting types for variable " ^ name))
      | None ->
          Symbols.add_static_var name ~t ~init:NoInitializer ~global:true);
      vd
  | Some Static ->
      let t, vinit =
        match init with
        | None ->
            if is_incomplete t then
              failwith "Incomplete array type without initializer";
            if Types.is_aggregate t then
              (t, Symbols.AggregateInit [ Types.InitZero (Types.size t) ])
            else (t, Symbols.Initial 0L)
        | Some init ->
            let typed, t = typecheck_initializer t init in
            if Types.is_aggregate t then
              (t, Symbols.AggregateInit (static_layout t typed))
            else (t, scalar_static_init t typed)
      in
      Symbols.add_static_var name ~t ~init:vinit ~global:false;
      { vd with t }
  | Some Typedef ->
      failwith "Internal error: typedef declaration reached variable typecheck"
  | None ->
      let t, typed_init =
        match init with
        | None ->
            if is_incomplete t then
              failwith "Incomplete array type without initializer";
            (t, None)
        | Some init ->
            let typed, t = typecheck_initializer t init in
            (t, Some typed)
      in
      Symbols.add_automatic_var name ~t;
      { vd with t; init = typed_init }

and typecheck_fn_decl ({ name; ret_type; params; body; storage_class } as fd) =
  (* parameters were already adjusted to pointers by the parser *)
  let fun_type =
    Types.FunType { param_types = List.map snd params; ret_type }
  in
  let has_body = Option.is_some body in
  let global = storage_class <> Some Static in
  let check_against_previous Symbols.{ t = prev_t; attrs } =
    if prev_t <> fun_type then
      failwith ("Redeclared function " ^ name ^ " with a different type")
    else
      match attrs with
      | Symbols.FunAttr { global = prev_global; defined = prev_defined; _ } ->
          if prev_defined && has_body then
            failwith ("Defined body of function " ^ name ^ " twice")
          else if prev_global && storage_class = Some Static then
            failwith "Static function declaration follows non-static"
          else (has_body || prev_defined, prev_global)
      | _ ->
          failwith
            "Internal error: symbol has function type but not function \
             attributes"
  in
  let defined, global =
    match Symbols.get_opt name with
    | Some old_d -> check_against_previous old_d
    | None -> (has_body, global)
  in
  Symbols.add_fun name ~t:fun_type ~defined ~global;
  List.iter
    (fun (_, t) ->
      if t = Types.Void then failwith "Parameter of type void";
      if Types.is_structure t && not (Hashtbl.mem Types.struct_table (tag_of t)) then
        failwith "Parameter of incomplete struct type";
      if is_incomplete t then failwith "Parameter of incomplete type")
    params;
  if has_body then
    List.iter (fun (p, t) -> Symbols.add_automatic_var p ~t) params;
  let prev_ret = !current_ret_type in
  current_ret_type := ret_type;
  let body = Option.map typecheck_block body in
  current_ret_type := prev_ret;
  { fd with params; body }

and tag_of = function
  | Types.Structure tag -> tag
  | _ -> failwith "Internal error: not a struct"

let typecheck_file_scope_var_decl ({ name; t; init; storage_class } as vd) =
  let t, current_init =
    match init with
    | None ->
        if is_incomplete t then
          failwith "Incomplete array type without initializer";
        ( t,
          if storage_class = Some Extern then Symbols.NoInitializer
          else Symbols.Tentative )
    | Some init ->
        let typed, t = typecheck_initializer t init in
        if Types.is_aggregate t then
          (t, Symbols.AggregateInit (static_layout t typed))
        else (t, scalar_static_init t typed)
  in
  let current_global = storage_class <> Some Static in
  let check_against_previous Symbols.{ t = prev_t; attrs } =
    (match prev_t with
    | FunType _ -> failwith "Function redeclared as variable"
    | _ ->
        if prev_t <> t then failwith ("Conflicting types for variable " ^ name));
    match attrs with
    | StaticAttr { global = prev_global; init = prev_init } ->
        let global =
          if storage_class = Some Extern then prev_global
          else if current_global = prev_global then current_global
          else failwith "Conflicting variable linkage"
        in
        let init =
          match (prev_init, current_init) with
          | (Initial _ | AggregateInit _), (Initial _ | AggregateInit _) ->
              failwith "Conflicting global variable definition"
          | (Initial _ | AggregateInit _), _ -> prev_init
          | Tentative, (Tentative | NoInitializer) -> Tentative
          | _, (Initial _ | AggregateInit _) | NoInitializer, _ -> current_init
        in
        (global, init)
    | _ ->
        failwith
          "Internal error, file-scope variable previously declared as local \
           variable or function" [@coverage off]
  in
  let global, init =
    match Symbols.get_opt name with
    | Some old_d -> check_against_previous old_d
    | None -> (current_global, current_init)
  in
  Symbols.add_static_var name ~t ~global ~init;
  { vd with t }

let typecheck_global_decl = function
  | FunDecl fd -> FunDecl (typecheck_fn_decl fd)
  | VarDecl vd -> VarDecl (typecheck_file_scope_var_decl vd)
  | StructDecl _ as d -> d
  | TypedefDecl _ as d -> d
  | EnumDecl _ as d -> d

let typecheck (Ast.Program decls) =
  Ast.Program (List.map typecheck_global_decl decls)
