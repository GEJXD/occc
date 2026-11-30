open Ast

let is_pointer = function Types.Pointer _ -> true | _ -> false
let is_null_constant e = match e.it with Constant (0L, _) -> true | _ -> false

let check_nonvoid loc t =
  if t = Types.Void then Ast.error loc "Use of void value"

let pointee = function
  | Types.Pointer t -> t
  | _ -> failwith "Internal error: not a pointer type"

let check_integer_operand loc t =
  match t with
  | Types.Pointer _ | Types.Array _ | Types.Structure _ | Types.Void
  | Types.FunType _ ->
      Ast.error loc "Invalid operand: expected an integer type"
  | _ -> ()

(* Scalars are integers and pointers; aggregates/void/functions are not valid
   operands of arithmetic or conditions. *)
let check_scalar_operand loc t =
  match t with
  | Types.Array _ | Types.Structure _ | Types.Void | Types.FunType _ ->
      Ast.error loc "Invalid operand: expected a scalar type"
  | _ -> ()

let struct_member (ctx : Context.t) ~loc tag member =
  match Types.get_struct_opt ctx.types tag with
  | None ->
      Ast.error loc
        ("Member access on incomplete struct type '" ^ Types.tag_display ctx.types tag ^ "'")
  | Some def ->
      List.find_opt
        (fun m -> m.Types.member_name = member)
        def.Types.members

let is_incomplete (ctx : Context.t) t = not (Types.is_complete ctx.types t)

(* C allows an incomplete array type in one declaration to be completed by a
   later declaration of the same object (and vice versa). *)
let compatible_types t1 t2 =
  t1 = t2
  ||
  match (t1, t2) with
  | Types.Array (e1, n1), Types.Array (e2, n2) ->
      e1 = e2 && (n1 = -1 || n2 = -1)
  | _ -> false

let completed_type prev cur =
  match (prev, cur) with
  | Types.Array (_, -1), Types.Array (_, n) when n >= 0 -> cur
  | _ -> prev

(* Type of an expression, computed from its structure (including integer
   promotions). Independent of the Cast nodes inserted below, so it works
   both during checking and on the annotated AST in later passes. *)
(* The function type denoted by a call target: a function designator has a
   function type directly; a function pointer points at one. *)
let fun_type_of loc t =
  match t with
  | Types.FunType _ -> t
  | Types.Pointer ft when Types.is_funtype ft -> ft
  | _ -> Ast.error loc "Called object is not a function or function pointer"

let rec get_type (ctx : Context.t) exp =
  match exp.it with
  | Constant (_, t) -> t
  | Cast (t, _) -> t
  | StringLiteral s -> Types.Array (Types.Char, String.length s + 1)
  | Var v -> (
      match Symbols.get_opt ctx.symbols v with
      | Some entry -> entry.t
      | None -> failwith ("Internal error: missing symbol '" ^ v ^ "'"))
  | AddrOf e -> Types.Pointer (get_type ctx e)
  | Deref e -> (
      match get_type ctx e with
      | Types.Pointer t -> t
      | _ -> Ast.error exp.loc "Dereference of non-pointer")
  | Dot (e, member) -> (
      match get_type ctx e with
      | Types.Structure tag -> (
          match struct_member ctx ~loc:exp.loc tag member with
          | Some m -> m.Types.member_type
          | None -> Ast.error exp.loc ("Struct has no member named " ^ member))
      | _ -> Ast.error exp.loc "Member access on a non-struct value")
  | SizeOfType _ | SizeOfExp _ -> Types.ULong
  | Unary (Not, _) -> Types.Int
  | Unary (_, e) -> Types.promote (get_type ctx e)
  | Binary (op, e1, e2) ->
      if op = And || op = Or then Types.Int
      else if Const_eval.is_comparison op then Types.Int
      else if Const_eval.is_shift op then Types.promote (get_type ctx e1)
      else
        let t1 = get_type ctx e1 and t2 = get_type ctx e2 in
        (match (op, t1, t2) with
        | Subtract, Types.Pointer _, Types.Pointer _ -> Types.Long
        | (Add | Subtract), Types.Pointer p, _ -> Types.Pointer p
        | Add, _, Types.Pointer p -> Types.Pointer p
        | _ -> Types.common_type ctx.types t1 t2)
  | Assignment (lhs, _) -> get_type ctx lhs
  | CompoundAssign (_, lhs, _) -> get_type ctx lhs
  | Conditional { then_result; else_result; _ } -> (
      let t1 = get_type ctx then_result and t2 = get_type ctx else_result in
      match (t1, t2) with
      | Types.Pointer _, _ -> t1
      | _, Types.Pointer _ -> t2
      | _ -> Types.common_type ctx.types t1 t2)
  | FunCall { f; _ } ->
      (match fun_type_of exp.loc (get_type ctx f) with
      | Types.FunType { ret_type; _ } -> ret_type
      | _ -> Ast.error exp.loc "Called object is not a function")
  | PreIncr e | PreDecr e | PostIncr e | PostDecr e -> get_type ctx e
  | Comma (_, e2) -> get_type ctx e2

(* Array-to-pointer decay: an array used as a value becomes a pointer to its
   first element. Represented as a cast to the element pointer; tacky_gen
   lowers it to the array's address. sizeof and address-of do NOT decay. *)
let decay (ctx : Context.t) e =
  match get_type ctx e with
  | Types.Array (elem, _) -> { it = Cast (Types.Pointer elem, e); loc = e.loc }
  (* a function designator used as a value decays to its address *)
  | Types.FunType _ -> { it = AddrOf e; loc = e.loc }
  | _ -> e

(* Insert a conversion unless the expression already has the target type.
   Implicit pointer conversions: between pointer types freely, from integer
   only for the null pointer constant; pointer to integer needs a cast. *)
let convert_to (ctx : Context.t) e t =
  let e = decay ctx e in
  let et = get_type ctx e in
  check_nonvoid e.loc et;
  if et = t then e
  else
    match (t, et) with
    | Types.Pointer pt, Types.Pointer pet ->
        (* object pointers convert freely; function pointers only to the same
           function type, and never to/from object pointers, implicitly *)
        if (Types.is_funtype pt || Types.is_funtype pet) && pt <> pet then
          Ast.error e.loc "Incompatible function pointer types"
        else { it = Cast (t, e); loc = e.loc }
    | Types.Pointer _, _ ->
        if is_null_constant e then { it = Cast (t, e); loc = e.loc }
        else Ast.error e.loc "Implicit conversion from integer to pointer"
    | _, Types.Pointer _ ->
        Ast.error e.loc "Implicit conversion from pointer to integer"
    | _, Types.Array _ -> Ast.error e.loc "Cannot convert to an array type"
    | _, Types.Structure _ -> Ast.error e.loc "Incompatible struct types"
    | _ -> { it = Cast (t, e); loc = e.loc }

(* Integer promotion: char- and short-sized operands become int. *)
let promote_exp (ctx : Context.t) e = convert_to ctx e (Types.promote (get_type ctx e))


let rec typecheck_exp (ctx : Context.t) exp =
  match exp.it with
  | Constant _ -> exp
  | Cast (t, e) ->
      (* explicit casts may convert freely between integers and pointers *)
      let e = typecheck_exp ctx e in
      let et = get_type ctx e in
      if et = Types.Void || t = Types.Void then
        Ast.error exp.loc "Cast involving void";
      if Types.is_aggregate t then Ast.error exp.loc "Cast to an aggregate type";
      if Types.is_aggregate et then
        (match (et, t) with
        | Types.Array (elem, _), Types.Pointer elem' when elem = elem' -> ()
        | _ -> Ast.error exp.loc "Cast from an aggregate type");
      { it = Cast (t, e); loc = exp.loc }
  | StringLiteral s ->
      (* lower to a private static char array holding the bytes and a NUL *)
      let name = Unique_ids.make_label ctx.ids "string" in
      let t = Types.Array (Types.Char, String.length s + 1) in
      let pieces =
        List.init (String.length s)
          (fun i -> Types.InitValue (Int64.of_int (Char.code s.[i]), Types.Char))
        @ [ Types.InitValue (0L, Types.Char) ]
      in
      Symbols.add_static_var ctx.symbols name ~t ~init:(Symbols.AggregateInit pieces)
        ~global:false;
      { it = Var name; loc = exp.loc }
  | Var _ -> exp
  | AddrOf e ->
      let e = typecheck_exp ctx e in
      (match e.it with
      | Var _ | Deref _ | Dot _ -> ()
      | _ -> Ast.error exp.loc "Address-of requires an lvalue");
      { it = AddrOf e; loc = exp.loc }
  | Deref e ->
      let e = typecheck_exp ctx e in
      if not (is_pointer (get_type ctx e)) then
        Ast.error exp.loc "Dereference of non-pointer";
      { it = Deref e; loc = exp.loc }
  | Dot (e, member) ->
      let e = typecheck_exp ctx e in
      (match get_type ctx e with
      | Types.Structure tag ->
          if struct_member ctx ~loc:exp.loc tag member = None then
            Ast.error exp.loc ("Struct has no member named " ^ member);
          { it = Dot (e, member); loc = exp.loc }
      | _ -> Ast.error exp.loc "Member access on a non-struct value")
  | SizeOfType Types.Void -> Ast.error exp.loc "sizeof void"
  | SizeOfType t when Types.is_funtype t -> Ast.error exp.loc "sizeof a function type"
  | SizeOfType t ->
      if not (Types.is_complete ctx.types t) then
        Ast.error exp.loc ("sizeof incomplete type: " ^ Types.to_string ctx.types t);
      { it = Constant (Int64.of_int (Types.size ctx.types t), Types.ULong); loc = exp.loc }
  | SizeOfExp e ->
      let e = typecheck_exp ctx e in
      let t = get_type ctx e in
      if t = Types.Void then Ast.error exp.loc "sizeof void expression";
      if Types.is_funtype t then Ast.error exp.loc "sizeof a function";
      if not (Types.is_complete ctx.types t) then
        Ast.error exp.loc ("sizeof incomplete expression type: " ^ Types.to_string ctx.types t);
      { it = Constant (Int64.of_int (Types.size ctx.types t), Types.ULong); loc = exp.loc }
  | FunCall { f; args } ->
      let f = typecheck_exp ctx f in
      let param_types, ret_type =
        match fun_type_of exp.loc (get_type ctx f) with
        | Types.FunType { param_types; ret_type } -> (param_types, ret_type)
        | _ -> Ast.error exp.loc "Called object is not a function"
      in
      if ret_type <> Types.Void && is_incomplete ctx ret_type then
        Ast.error exp.loc
          ("Function returns incomplete type: " ^ Types.to_string ctx.types ret_type);
      if List.length args <> List.length param_types then
        Ast.error exp.loc "Function called with wrong number of arguments";
      let args =
        List.map2 (fun a t -> convert_to ctx (typecheck_exp ctx a) t) args param_types
      in
      { it = FunCall { f; args }; loc = exp.loc }
  | Comma (e1, e2) ->
      let e1 = typecheck_exp ctx e1 in
      let e2 = decay ctx (typecheck_exp ctx e2) in
      { it = Comma (e1, e2); loc = exp.loc }
  | Unary (Not, inner) -> { it = Unary (Not, typecheck_cond ctx inner); loc = exp.loc }
  | Unary (op, inner) ->
      let inner = typecheck_exp ctx inner in
      check_integer_operand inner.loc (get_type ctx inner);
      { it = Unary (op, promote_exp ctx inner); loc = exp.loc }
  | PreIncr e -> { it = PreIncr (check_modifiable ctx e); loc = exp.loc }
  | PreDecr e -> { it = PreDecr (check_modifiable ctx e); loc = exp.loc }
  | PostIncr e -> { it = PostIncr (check_modifiable ctx e); loc = exp.loc }
  | PostDecr e -> { it = PostDecr (check_modifiable ctx e); loc = exp.loc }
  | Binary (op, e1, e2) ->
      let e1 = decay ctx (typecheck_exp ctx e1) and e2 = decay ctx (typecheck_exp ctx e2) in
      let t1 = get_type ctx e1 and t2 = get_type ctx e2 in
      check_nonvoid e1.loc t1;
      check_nonvoid e2.loc t2;
      check_scalar_operand e1.loc t1;
      check_scalar_operand e2.loc t2;
      if op = And || op = Or then { it = Binary (op, e1, e2); loc = exp.loc }
      else if Const_eval.is_shift op then begin
        if is_pointer t1 then Ast.error e1.loc "Shift of a pointer";
        { it = Binary (op, promote_exp ctx e1, e2); loc = exp.loc }
      end
      else if Const_eval.is_comparison op then
        match (t1, t2) with
        | Types.Pointer _, Types.Pointer _ ->
            { it = Binary (op, e1, convert_to ctx e2 t1); loc = exp.loc }
        | Types.Pointer _, _ when is_null_constant e2 ->
            { it = Binary (op, e1, convert_to ctx e2 t1); loc = exp.loc }
        | _, Types.Pointer _ when is_null_constant e1 ->
            { it = Binary (op, convert_to ctx e1 t2, e2); loc = exp.loc }
        | Types.Pointer _, _ | _, Types.Pointer _ ->
            Ast.error exp.loc "Comparison between pointer and integer"
        | _ ->
            let t = Types.common_type ctx.types t1 t2 in
            { it = Binary (op, convert_to ctx e1 t, convert_to ctx e2 t); loc = exp.loc }
      else if op = Add || op = Subtract then
        match (t1, t2) with
        | Types.Pointer p1, Types.Pointer p2 ->
            if op = Add then Ast.error exp.loc "Cannot add two pointers";
            if p1 <> p2 then
              Ast.error exp.loc "Pointer difference requires compatible pointer types";
            if Types.is_funtype p1 then
              Ast.error exp.loc "Arithmetic on function pointers";
            if p1 = Types.Void then Ast.error exp.loc "Pointer arithmetic on void*";
            if not (Types.is_complete ctx.types p1) then
              Ast.error exp.loc ("Pointer arithmetic on incomplete type " ^ Types.to_string ctx.types p1);
            { it = Binary (Subtract, e1, e2); loc = exp.loc }
        | Types.Pointer p, _ ->
            if Types.is_funtype p then
              Ast.error exp.loc "Arithmetic on function pointers";
            if p = Types.Void then Ast.error exp.loc "Pointer arithmetic on void*";
            if not (Types.is_complete ctx.types p) then
              Ast.error exp.loc ("Pointer arithmetic on incomplete type " ^ Types.to_string ctx.types p);
            check_integer_operand e2.loc t2;
            { it = Binary (op, e1, convert_to ctx e2 Types.Long); loc = exp.loc }
        | _, Types.Pointer p ->
            if op = Subtract then
              Ast.error exp.loc "Cannot subtract a pointer from an integer";
            if Types.is_funtype p then
              Ast.error exp.loc "Arithmetic on function pointers";
            if p = Types.Void then Ast.error exp.loc "Pointer arithmetic on void*";
            if not (Types.is_complete ctx.types p) then
              Ast.error exp.loc ("Pointer arithmetic on incomplete type " ^ Types.to_string ctx.types p);
            check_integer_operand e1.loc t1;
            { it = Binary (Add, convert_to ctx e1 Types.Long, e2); loc = exp.loc }
        | _ ->
            let t = Types.common_type ctx.types t1 t2 in
            { it = Binary (op, convert_to ctx e1 t, convert_to ctx e2 t); loc = exp.loc }
      else begin
        if is_pointer t1 || is_pointer t2 then
          Ast.error exp.loc "Invalid operands to binary operator";
        let t = Types.common_type ctx.types t1 t2 in
        { it = Binary (op, convert_to ctx e1 t, convert_to ctx e2 t); loc = exp.loc }
      end
  | Assignment (lhs, rhs) ->
      let lhs = typecheck_exp ctx lhs and rhs = typecheck_exp ctx rhs in
      let lt = get_type ctx lhs in
      if Types.is_array lt then Ast.error lhs.loc "Array is not assignable";
      if Types.is_funtype lt then Ast.error lhs.loc "Function is not assignable";
      { it = Assignment (lhs, convert_to ctx rhs lt); loc = exp.loc }
  | CompoundAssign (op, lhs, rhs) ->
      let lhs = typecheck_exp ctx lhs and rhs = typecheck_exp ctx rhs in
      let lt = get_type ctx lhs in
      check_scalar_operand lhs.loc lt;
      if is_pointer lt then begin
        match op with
        | AddAssign | SubtractAssign ->
            if Types.is_funtype (pointee lt) then
              Ast.error lhs.loc "Arithmetic on function pointers";
            if pointee lt = Types.Void then
              Ast.error lhs.loc "Pointer arithmetic on void*";
            if not (Types.is_complete ctx.types (pointee lt)) then
              Ast.error lhs.loc
                ("Pointer arithmetic on incomplete type "
                ^ Types.to_string ctx.types (pointee lt));
            check_integer_operand rhs.loc (get_type ctx rhs);
            { it = CompoundAssign (op, lhs, convert_to ctx rhs Types.Long); loc = exp.loc }
        | _ -> Ast.error exp.loc "Invalid compound assignment on pointer"
      end
      else
        (* integer conversions happen at lowering: promote, compute at the
           common type, convert the result back to the left operand's type *)
        { it = CompoundAssign (op, lhs, rhs); loc = exp.loc }
  | Conditional { condition; then_result; else_result } ->
      let condition = typecheck_cond ctx condition in
      let then_result = decay ctx (typecheck_exp ctx then_result)
      and else_result = decay ctx (typecheck_exp ctx else_result) in
      let t1 = get_type ctx then_result and t2 = get_type ctx else_result in
      check_nonvoid then_result.loc t1;
      check_nonvoid else_result.loc t2;
      check_scalar_operand then_result.loc t1;
      check_scalar_operand else_result.loc t2;
      let t =
        match (t1, t2) with
        | Types.Pointer _, Types.Pointer _ ->
            if t1 = t2 then t1
            else Ast.error exp.loc "Incompatible pointer types in conditional"
        | Types.Pointer _, _ when is_null_constant else_result -> t1
        | _, Types.Pointer _ when is_null_constant then_result -> t2
        | Types.Pointer _, _ | _, Types.Pointer _ ->
            Ast.error exp.loc "Incompatible operands in conditional"
        | _ -> Types.common_type ctx.types t1 t2
      in
      { it =
          Conditional
            {
              condition;
              then_result = convert_to ctx then_result t;
              else_result = convert_to ctx else_result t;
            };
        loc = exp.loc }

(* conditions are evaluated for truth; only scalars qualify *)
and typecheck_cond (ctx : Context.t) e =
  let e = decay ctx (typecheck_exp ctx e) in
  check_scalar_operand e.loc (get_type ctx e);
  e

and check_modifiable (ctx : Context.t) e =
  let e = typecheck_exp ctx e in
  check_scalar_operand e.loc (get_type ctx e);
  e

let rec typecheck_block (ctx : Context.t) ~ret_type ?switch_ct (Block blk) =
  Block (List.map (typecheck_block_item ctx ~ret_type ?switch_ct) blk)

and typecheck_block_item (ctx : Context.t) ~ret_type ?switch_ct = function
  | S s -> S (typecheck_statement ctx ~ret_type ?switch_ct s)
  | D d -> D (typecheck_local_decl ctx d)

and typecheck_statement (ctx : Context.t) ~ret_type ?switch_ct stmt =
  match stmt.it with
  | Return None ->
      if ret_type <> Types.Void then
        Ast.error stmt.loc "return without a value in non-void function";
      stmt
  | Return (Some e) ->
      if ret_type = Types.Void then
        Ast.error stmt.loc "return with a value in void function";
      { it = Return (Some (convert_to ctx (typecheck_exp ctx e) ret_type)); loc = stmt.loc }
  | Expression e -> { it = Expression (typecheck_exp ctx e); loc = stmt.loc }
  | If { condition; then_clause; else_clause } ->
      { it =
          If
            {
              condition = typecheck_cond ctx condition;
              then_clause = typecheck_statement ctx ~ret_type ?switch_ct then_clause;
              else_clause =
                Option.map (typecheck_statement ctx ~ret_type ?switch_ct) else_clause;
            };
        loc = stmt.loc }
  | Compound blk ->
      { it = Compound (typecheck_block ctx ~ret_type ?switch_ct blk); loc = stmt.loc }
  | While { condition; body; id } ->
      { it =
          While
            {
              condition = typecheck_cond ctx condition;
              body = typecheck_statement ctx ~ret_type ?switch_ct body;
              id;
            };
        loc = stmt.loc }
  | DoWhile { body; condition; id } ->
      { it =
          DoWhile
            {
              body = typecheck_statement ctx ~ret_type ?switch_ct body;
              condition = typecheck_cond ctx condition;
              id;
            };
        loc = stmt.loc }
  | For { init; condition; post; body; id } ->
      let init =
        match init with
        | InitDecl ds ->
            InitDecl
              (List.map
                 (fun (d : Ast.variable_declaration) ->
                   (match d.storage_class with
                   | Some _ ->
                       Ast.error d.loc
                         "Storage class not permitted on declaration in for loop header"
                   | None -> ());
                   typecheck_local_var_decl ctx d)
                 ds)
        | InitExp e -> InitExp (Option.map (typecheck_exp ctx) e)
      in
      { it =
          For
            {
              init;
              condition = Option.map (typecheck_cond ctx) condition;
              post = Option.map (typecheck_exp ctx) post;
              body = typecheck_statement ctx ~ret_type ?switch_ct body;
              id;
            };
        loc = stmt.loc }
  | Label (name, s) ->
      { it = Label (name, typecheck_statement ctx ~ret_type ?switch_ct s); loc = stmt.loc }
  | Goto _ -> stmt
  | Switch sw ->
      let condition = typecheck_exp ctx sw.condition in
      let ct = Types.promote (get_type ctx condition) in
      if not (Types.is_integer ct) then
        Ast.error stmt.loc "Switch condition must have integer type";
      { it =
          Switch
            {
              sw with
              condition = convert_to ctx condition ct;
              body = typecheck_statement ctx ~ret_type ~switch_ct:ct sw.body;
            };
        loc = stmt.loc }
  | Case (label, s) -> (
      match switch_ct with
      | None -> Ast.error stmt.loc "Case label not within a switch statement"
      | Some ct ->
          let label = typecheck_exp ctx label in
          if not (Types.is_integer (get_type ctx label)) then
            Ast.error label.loc "Case label must have integer type";
          (match Const_eval.eval ctx.types label with
          | Some (v, _) ->
              { it =
                  Case
                    ( { it = Constant (Types.normalize ct v, ct); loc = label.loc },
                      typecheck_statement ctx ~ret_type ~switch_ct:ct s );
                loc = stmt.loc }
          | None -> Ast.error label.loc "Case label does not reduce to an integer constant"))
  | Default s -> (
      match switch_ct with
      | None -> Ast.error stmt.loc "Default label not within a switch statement"
      | Some ct ->
          { it = Default (typecheck_statement ctx ~ret_type ~switch_ct:ct s); loc = stmt.loc })
  | Null | Break _ | Continue _ -> stmt

and typecheck_local_decl (ctx : Context.t) d =
  match d.it with
  | VarDecl vd -> { it = VarDecl (typecheck_local_var_decl ctx vd); loc = d.loc }
  | FunDecl fd -> { it = FunDecl (typecheck_fn_decl ctx fd); loc = d.loc }
  | StructDecl _ | TypedefDecl _ | EnumDecl _ -> d

(* ---- Initializer checking ----
   [consume_init] initializes one object of type [t] from a stream of
   initializers, returning the typed initializer and the unconsumed rest.
   Aggregates with their own braces consume exactly that list; without braces
   they consume sub-objects from the enclosing (flat) stream — brace elision. *)
and consume_init (ctx : Context.t) ~loc t stream =
  if Types.is_aggregate t then begin
    (match t with
    | Types.Structure _ when not (Types.is_complete ctx.types t) ->
        Ast.error loc ("Initializer for incomplete type: " ^ Types.to_string ctx.types t)
    | Types.Array (elem, _) when not (Types.is_complete ctx.types elem) ->
        Ast.error loc ("Array element type is incomplete: " ^ Types.to_string ctx.types elem)
    | _ -> ());
    match stream with
    | CompoundInit inits :: rest -> (CompoundInit (fill_aggregate ctx ~loc t inits), rest)
    | SingleInit { it = StringLiteral s; _ } :: rest
      when match t with Types.Array (Types.Char, _) -> true | _ -> false ->
        (string_init ~loc t s, rest)
    | SingleInit e :: rest when Types.is_structure t && get_type ctx e = t ->
        (SingleInit (convert_to ctx (typecheck_exp ctx e) t), rest)
    | _ ->
        let filled, rest = consume_flat ctx ~loc t stream in
        (CompoundInit filled, rest)
  end
  else
    match stream with
    | SingleInit e :: rest ->
        (SingleInit (convert_to ctx (typecheck_exp ctx e) t), rest)
    | CompoundInit inits :: rest -> (
        match consume_init ctx ~loc t inits with
        | init, [] -> (init, rest)
        | _ -> Ast.error loc "Excess initializers for scalar")
    | [] -> (SingleInit { it = Constant (0L, t); loc }, [])

and string_init ~loc t s =
  let len = String.length s + 1 in
  let n = match t with Types.Array (_, n) -> n | _ -> -1 in
  (* C permits a string literal to initialize an exactly-sized array without
     storing the terminating NUL. *)
  if n >= 0 && n < String.length s then
    Ast.error loc "String literal too long for char array";
  let bytes = List.init (String.length s) (fun i -> Char.code s.[i]) @ [ 0 ] in
  let inits =
    List.map
      (fun c -> SingleInit { it = Constant (Int64.of_int c, Types.Char); loc })
      bytes
  in
  let inits =
    if n >= 0 && n < len then List.filteri (fun i _ -> i < n) inits
    else if n > len then
      inits @ List.init (n - len) (fun _ -> SingleInit { it = Constant (0L, Types.Char); loc })
    else inits
  in
  CompoundInit inits

and fill_aggregate (ctx : Context.t) ~loc t inits =
  match t with
  | Types.Array (elem, n) ->
      let rec go i stream acc =
        if n >= 0 && i >= n then begin
          if stream <> [] then Ast.error loc "Excess elements in array initializer";
          List.rev acc
        end
        else if n < 0 && stream = [] then List.rev acc
        else
          let init, rest = consume_init ctx ~loc elem stream in
          go (i + 1) rest (init :: acc)
      in
      go 0 inits []
  | Types.Structure tag ->
      let members = (Types.get_struct ctx.types tag).Types.members in
      let rec go ms stream acc =
        match ms with
        | [] ->
            if stream <> [] then Ast.error loc "Excess elements in struct initializer";
            List.rev acc
        | m :: rest_m ->
            let init, rest_s = consume_init ctx ~loc m.Types.member_type stream in
            go rest_m rest_s (init :: acc)
      in
      go members inits []
  | _ -> failwith "Internal error: fill_aggregate on a scalar"

and consume_flat (ctx : Context.t) ~loc t stream =
  match t with
  | Types.Array (elem, n) ->
      let rec go i stream acc =
        if n >= 0 && i >= n then (List.rev acc, stream)
        else
          match stream with
          | [] -> (List.rev acc, [])
          | _ ->
              let init, rest = consume_init ctx ~loc elem stream in
              go (i + 1) rest (init :: acc)
      in
      go 0 stream []
  | Types.Structure tag ->
      let members = (Types.get_struct ctx.types tag).Types.members in
      let rec go ms stream acc =
        match ms with
        | [] -> (List.rev acc, stream)
        | m :: rest_m ->
            let init, rest_s = consume_init ctx ~loc m.Types.member_type stream in
            go rest_m rest_s (init :: acc)
      in
      go members stream []
  | _ -> failwith "Internal error: consume_flat on a scalar"

and infer_array_size t typed =
  match (t, typed) with
  | Types.Array (elem, -1), CompoundInit inits ->
      Types.Array (elem, List.length inits)
  | _ -> t

and typecheck_initializer (ctx : Context.t) ~loc t init =
  let typed, rest = consume_init ctx ~loc t [ init ] in
  if rest <> [] then Ast.error loc "Excess initializers";
  let t = infer_array_size t typed in
  (typed, t)

(* Flatten a typed initializer into static pieces (values, zero padding,
   addresses) in layout order, for static / file-scope objects. *)
and static_layout (ctx : Context.t) t typed =
  match (t, typed) with
  | Types.Array _, CompoundInit inits ->
      let elem = match t with Types.Array (e, _) -> e | _ -> assert false in
      List.concat_map (static_layout ctx elem) inits
  | Types.Structure tag, CompoundInit inits ->
      let def = Types.get_struct ctx.types tag in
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
            let sub = static_layout ctx m.Types.member_type init in
            pad @ sub
            @ go
                (m.Types.member_offset + Types.size ctx.types m.Types.member_type)
                rest_m rest_i
        | _ -> failwith "Internal error: struct initializer mismatch"
      in
      go 0 def.Types.members inits
  | _, SingleInit e -> (
      match address_constant ctx e with
      | Some (name, off) -> [ Types.InitAddr (name, off, Types.size ctx.types t) ]
      | None -> (
          match Const_eval.eval ctx.types e with
          | Some (v, _) -> [ Types.InitValue (Types.normalize t v, t) ]
          | None -> Ast.error e.loc "Non-constant initializer for static object"))
  | _ -> failwith "Internal error: static_layout mismatch"

(* A static initializer may hold the address of a static object, a function,
   or the decayed address of a string literal / array. *)
and address_constant (ctx : Context.t) e =
  let int_offset e =
    match Const_eval.eval ctx.types e with
    | Some (v, _) -> Some (Int64.to_int v)
    | None -> None
  in
  let scale_of ptr_t =
    match ptr_t with Types.Pointer p -> Types.size ctx.types p | _ -> 1
  in
  let static_base name =
    match Symbols.get_opt ctx.symbols name with
    | Some { attrs = StaticAttr _ | FunAttr _; _ } -> Some (name, 0)
    | _ -> None
  in
  let rec go e =
    match e.it with
    | AddrOf l -> place l
    | Cast (Types.Pointer _, ({ it = Var name; _ } as v))
      when Types.is_array (get_type ctx v)
           || Types.is_funtype (get_type ctx v) ->
        static_base name
    | Cast (_, e) -> go e
    | Binary (Add, a, b) -> (
        match go a with
        | Some (n, off) ->
            Option.map
              (fun k -> (n, off + (k * scale_of (get_type ctx a))))
              (int_offset b)
        | None ->
            Option.bind (go b) (fun (n, off) ->
                Option.map
                  (fun k -> (n, off + (k * scale_of (get_type ctx b))))
                  (int_offset a)))
    | Binary (Subtract, a, b) ->
        Option.bind (go a) (fun (n, off) ->
            Option.map
              (fun k -> (n, off - (k * scale_of (get_type ctx a))))
              (int_offset b))
    | _ -> None
  and place l =
    match l.it with
    | Var name -> static_base name
    | Deref p -> go p
    | Dot (base, member) -> (
        match place base with
        | Some (n, off) -> (
            match get_type ctx base with
            | Types.Structure tag -> (
                match struct_member ctx ~loc:l.loc tag member with
                | Some m -> Some (n, off + m.Types.member_offset)
                | None -> None)
            | _ -> None)
        | None -> None)
    | _ -> None
  in
  go e

and scalar_static_init (ctx : Context.t) t typed =
  match typed with
  | SingleInit e -> (
      match address_constant ctx e with
      | Some (name, off) ->
          Symbols.AggregateInit [ Types.InitAddr (name, off, Types.size ctx.types t) ]
      | None -> (
          match Const_eval.eval ctx.types e with
          | Some (v, _) -> Symbols.Initial (Types.normalize t v)
          | None -> Ast.error e.loc "Non-constant initializer for static object"))
  | _ -> failwith "Internal error: scalar initializer expected"

and typecheck_local_var_decl (ctx : Context.t) ({ name; t; init; storage_class } as vd) =
  match storage_class with
  | Some Extern ->
      if Option.is_some init then
        Ast.error vd.loc "initializer on local extern declaration";
      (match Symbols.get_opt ctx.symbols name with
      | Some { t = prev_t; attrs } -> (
          match prev_t with
          | FunType _ -> Ast.error vd.loc "Function redeclared as variable"
          | _ ->
              if not (compatible_types prev_t t) then
                Ast.error vd.loc ("Conflicting types for variable " ^ name);
              (match attrs with
              | StaticAttr { init; global } ->
                  Symbols.add_static_var ctx.symbols name ~t:(completed_type prev_t t)
                    ~init ~global
              | _ -> ()))
      | None ->
          Symbols.add_static_var ctx.symbols name ~t ~init:NoInitializer ~global:true);
      vd
  | Some Static -> (
      match init with
      | None ->
          if is_incomplete ctx t then
            Ast.error vd.loc ("Incomplete type for static variable " ^ name);
          let vinit =
            if Types.is_aggregate t then
              Symbols.AggregateInit [ Types.InitZero (Types.size ctx.types t) ]
            else Symbols.Initial 0L
          in
          Symbols.add_static_var ctx.symbols name ~t ~init:vinit ~global:false;
          { vd with t }
      | Some init ->
          (* Make the object visible to its own initializer, then replace the
             provisional entry with the final inferred type/initializer. *)
          Symbols.add_static_var ctx.symbols name ~t ~init:NoInitializer ~global:false;
          let typed, t = typecheck_initializer ctx ~loc:vd.loc t init in
          if is_incomplete ctx t then
            Ast.error vd.loc ("Incomplete type for static variable " ^ name);
          let vinit =
            if Types.is_aggregate t then
              Symbols.AggregateInit (static_layout ctx t typed)
            else scalar_static_init ctx t typed
          in
          Symbols.add_static_var ctx.symbols name ~t ~init:vinit ~global:false;
          { vd with t })
  | Some Typedef ->
      failwith "Internal error: typedef declaration reached variable typecheck"
  | None -> (
      match init with
      | None ->
          if is_incomplete ctx t then
            Ast.error vd.loc ("Incomplete type for variable " ^ name);
          Symbols.add_automatic_var ctx.symbols name ~t;
          { vd with t; init = None }
      | Some init ->
          Symbols.add_automatic_var ctx.symbols name ~t;
          let typed, t = typecheck_initializer ctx ~loc:vd.loc t init in
          if is_incomplete ctx t then
            Ast.error vd.loc ("Incomplete type for variable " ^ name);
          Symbols.add_automatic_var ctx.symbols name ~t;
          { vd with t; init = Some typed })

and typecheck_fn_decl (ctx : Context.t) ({ name; ret_type; params; body; storage_class } as fd) =
  (* parameters were already adjusted to pointers by the parser *)
  let fun_type =
    Types.FunType { param_types = List.map snd params; ret_type }
  in
  if ret_type <> Types.Void && is_incomplete ctx ret_type then
    Ast.error fd.loc
      ("Function returns incomplete type: " ^ Types.to_string ctx.types ret_type);
  let has_body = Option.is_some body in
  let global = storage_class <> Some Static in
  let check_against_previous Symbols.{ t = prev_t; attrs } =
    if prev_t <> fun_type then
      Ast.error fd.loc ("Redeclared function " ^ name ^ " with a different type")
    else
      match attrs with
      | Symbols.FunAttr { global = prev_global; defined = prev_defined; _ } ->
          if prev_defined && has_body then
            Ast.error fd.loc ("Defined body of function " ^ name ^ " twice")
          else if prev_global && storage_class = Some Static then
            Ast.error fd.loc "Static function declaration follows non-static"
          else (has_body || prev_defined, prev_global)
      | _ ->
          failwith
            "Internal error: symbol has function type but not function \
             attributes"
  in
  let defined, global =
    match Symbols.get_opt ctx.symbols name with
    | Some old_d -> check_against_previous old_d
    | None -> (has_body, global)
  in
  Symbols.add_fun ctx.symbols name ~t:fun_type ~defined ~global;
  List.iter
    (fun (_, t) ->
      if t = Types.Void then Ast.error fd.loc "Parameter of type void";
      if is_incomplete ctx t then
        Ast.error fd.loc ("Parameter has incomplete type: " ^ Types.to_string ctx.types t))
    params;
  if has_body then
    List.iter (fun (p, t) -> Symbols.add_automatic_var ctx.symbols p ~t) params;
  let body = Option.map (typecheck_block ctx ~ret_type) body in
  { fd with params; body }

let typecheck_file_scope_var_decl (ctx : Context.t) ({ name; t; init; storage_class } as vd) =
  let current_global = storage_class <> Some Static in
  let old_entry = Symbols.get_opt ctx.symbols name in
  let typed_init_for t init =
    let typed, t = typecheck_initializer ctx ~loc:vd.loc t init in
    if is_incomplete ctx t then
      Ast.error vd.loc ("Incomplete type for variable " ^ name);
    if Types.is_aggregate t then
      (t, Symbols.AggregateInit (static_layout ctx t typed))
    else (t, scalar_static_init ctx t typed)
  in
  let t, current_init =
    match init with
    | None ->
        if storage_class <> Some Extern && is_incomplete ctx t then
          Ast.error vd.loc ("Incomplete type for variable " ^ name);
        ( t,
          if storage_class = Some Extern then Symbols.NoInitializer
          else Symbols.Tentative )
    | Some init ->
        (* The declared identifier is in scope in its own initializer. If this
           is the first declaration, install a provisional entry so that
           [sizeof x] / [&x] can find it. *)
        (match old_entry with
        | None ->
            Symbols.add_static_var ctx.symbols name ~t ~init:NoInitializer
              ~global:current_global
        | Some _ -> ());
        typed_init_for t init
  in
  let check_against_previous Symbols.{ t = prev_t; attrs } =
    (match prev_t with
    | FunType _ -> Ast.error vd.loc "Function redeclared as variable"
    | _ ->
        if not (compatible_types prev_t t) then
          Ast.error vd.loc ("Conflicting types for variable " ^ name));
    match attrs with
    | StaticAttr { global = prev_global; init = prev_init } ->
        let global =
          if storage_class = Some Extern then prev_global
          else if current_global = prev_global then current_global
          else Ast.error vd.loc "Conflicting variable linkage"
        in
        let init =
          match (prev_init, current_init) with
          | (Initial _ | AggregateInit _), (Initial _ | AggregateInit _) ->
              Ast.error vd.loc "Conflicting global variable definition"
          | (Initial _ | AggregateInit _), _ -> prev_init
          | Tentative, (Tentative | NoInitializer) -> Tentative
          | _, (Initial _ | AggregateInit _) | NoInitializer, _ -> current_init
        in
        (global, init, completed_type prev_t t)
    | _ ->
        failwith
          "Internal error, file-scope variable previously declared as local \
           variable or function" [@coverage off]
  in
  let global, init, t =
    match old_entry with
    | Some old_d -> check_against_previous old_d
    | None -> (current_global, current_init, t)
  in
  Symbols.add_static_var ctx.symbols name ~t ~global ~init;
  { vd with t }

let typecheck_global_decl (ctx : Context.t) d =
  match d.it with
  | FunDecl fd -> { it = FunDecl (typecheck_fn_decl ctx fd); loc = d.loc }
  | VarDecl vd -> { it = VarDecl (typecheck_file_scope_var_decl ctx vd); loc = d.loc }
  | StructDecl _ | TypedefDecl _ | EnumDecl _ -> d

let typecheck (ctx : Context.t) (Ast.Program decls) =
  Ast.Program (List.map (typecheck_global_decl ctx) decls)