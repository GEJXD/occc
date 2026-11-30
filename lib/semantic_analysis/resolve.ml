open Ast
module StringMap = Map.Make (String)
module StringSet = Set.Make (String)

type var_entry = {
  unique_name : string;
  from_current_block : bool; (* whether defined at the current scope *)
  has_linkage : bool; (* whether an identifier has external linkage *)
}

(* return a copy of the map with from_current_block set to false, since the new
   declaration can shadow the external declaration *)
let copy_identifier_map id_map =
  StringMap.map (fun entry -> { entry with from_current_block = false }) id_map

let rec check_lvalue e =
  match e.it with
  | Var _ | Deref _ -> true
  | Dot (inner, _) -> check_lvalue inner
  | _ -> false

let rec resolve_exp id_map e =
  match e.it with
  | Constant _ -> e
  | Cast (t, inner) ->
      { it = Cast (t, resolve_exp id_map inner); loc = e.loc }
  | AddrOf inner ->
      let inner' = resolve_exp id_map inner in
      if check_lvalue inner' then { it = AddrOf inner'; loc = e.loc }
      else
        Ast.error e.loc
          (Format.asprintf "Expected lvalue for address-of, found %a"
             pp_exp_node inner'.it)
  | Deref inner -> { it = Deref (resolve_exp id_map inner); loc = e.loc }
  | StringLiteral _ -> e
  | Dot (inner, member) ->
      { it = Dot (resolve_exp id_map inner, member); loc = e.loc }
  | SizeOfType _ -> e
  | SizeOfExp inner ->
      { it = SizeOfExp (resolve_exp id_map inner); loc = e.loc }
  | Assignment (left, right) ->
      if check_lvalue left then
        {
          it = Assignment (resolve_exp id_map left, resolve_exp id_map right);
          loc = e.loc;
        }
      else
        Ast.error e.loc
          (Format.asprintf
             "Expected expression on left-hand side of assignment statement, \
              found %a"
             pp_exp_node left.it)
  | Var id -> begin
      (* id_map return a record, not a string *)
      try { it = Var (StringMap.find id id_map).unique_name; loc = e.loc }
      with Not_found ->
        Ast.error e.loc (Printf.sprintf "Undeclared variable %s" id)
    end
  | Unary (op, inner) ->
      { it = Unary (op, resolve_exp id_map inner); loc = e.loc }
  | PreIncr inner ->
      let inner' = resolve_exp id_map inner in
      if check_lvalue inner' then { it = PreIncr inner'; loc = e.loc }
      else
        Ast.error e.loc
          (Format.asprintf "Expected lvalue for prefix ++, found %a"
             pp_exp_node inner'.it)
  | PreDecr inner ->
      let inner' = resolve_exp id_map inner in
      if check_lvalue inner' then { it = PreDecr inner'; loc = e.loc }
      else
        Ast.error e.loc
          (Format.asprintf "Expected lvalue for prefix --, found %a"
             pp_exp_node inner'.it)
  | PostIncr inner ->
      let inner' = resolve_exp id_map inner in
      if check_lvalue inner' then { it = PostIncr inner'; loc = e.loc }
      else
        Ast.error e.loc
          (Format.asprintf "Expected lvalue for postfix ++, found %a"
             pp_exp_node inner'.it)
  | PostDecr inner ->
      let inner' = resolve_exp id_map inner in
      if check_lvalue inner' then { it = PostDecr inner'; loc = e.loc }
      else
        Ast.error e.loc
          (Format.asprintf "Expected lvalue for postfix --, found %a"
             pp_exp_node inner'.it)
  | Binary (op, e1, e2) ->
      {
        it = Binary (op, resolve_exp id_map e1, resolve_exp id_map e2);
        loc = e.loc;
      }
  | Conditional { condition; then_result; else_result } ->
      {
        it =
          Conditional
            {
              condition = resolve_exp id_map condition;
              then_result = resolve_exp id_map then_result;
              else_result = resolve_exp id_map else_result;
            };
        loc = e.loc;
      }
  | CompoundAssign (op, left, right) ->
      if check_lvalue left then
        {
          it =
            CompoundAssign (op, resolve_exp id_map left, resolve_exp id_map right);
          loc = e.loc;
        }
      else
        Ast.error e.loc
          (Format.asprintf
             "Expected expression on left-hand side of assignment statement, \
              found %a"
             pp_exp_node left.it)
  (* The callee is an expression: a function name (direct call) or a
     function-pointer value (indirect call). *)
  | FunCall { f; args } ->
      {
        it =
          FunCall
            {
              f = resolve_exp id_map f;
              args = List.map (resolve_exp id_map) args;
            };
        loc = e.loc;
      }
  | Comma (e1, e2) ->
      { it = Comma (resolve_exp id_map e1, resolve_exp id_map e2); loc = e.loc }

let resolve_optional_exp id_map = Option.map (resolve_exp id_map)

(* add new local variable to current scope *)
let resolve_local_var_helper (ctx : Context.t) id_map name storage_class loc =
  let _ =
    begin match StringMap.find_opt name id_map with
    | Some { from_current_block = true; has_linkage; _ } ->
        (* variable is stored in the map and was defined in the current block *)
        if not (has_linkage && storage_class = Some Extern) then
          Ast.error loc "Duplicate variable declaration"
        else ()
    | _ -> ()
    end
  in
  let entry =
    if storage_class = Some Extern then
      { unique_name = name; from_current_block = true; has_linkage = true }
    else
      let unique_name = Unique_ids.make_named_temporary ctx.ids name in
      { unique_name; from_current_block = true; has_linkage = false }
  in
  let new_map = StringMap.add name entry id_map in
  (new_map, entry.unique_name)

let rec resolve_init id_map = function
  | SingleInit e -> SingleInit (resolve_exp id_map e)
  | CompoundInit inits -> CompoundInit (List.map (resolve_init id_map) inits)

let resolve_local_var_declaration (ctx : Context.t) id_map (vd : variable_declaration) =
  let new_map, unique_name =
    resolve_local_var_helper ctx id_map vd.name vd.storage_class vd.loc
  in
  let resolved_init = Option.map (resolve_init new_map) vd.init in
  (new_map, { vd with name = unique_name; init = resolved_init })

let resolve_for_init (ctx : Context.t) id_map = function
  | InitExp e -> (id_map, InitExp (resolve_optional_exp id_map e))
  | InitDecl ds ->
      let new_map, resolved =
        List.fold_left
          (fun (m, acc) d ->
            let m', d' = resolve_local_var_declaration ctx m d in
            (m', d' :: acc))
          (id_map, []) ds
      in
      (new_map, InitDecl (List.rev resolved))

(* Labels have function scope: collect every label in a function body,
   reject duplicates, and assign each a unique name so labels from different
   functions cannot collide in the generated assembly. *)
let rec collect_labels acc s =
  match s.it with
  | Label (name, inner) -> collect_labels ((name, s.loc) :: acc) inner
  | Compound (Block items) ->
      List.fold_left
        (fun acc item ->
          match item with S s -> collect_labels acc s | D _ -> acc)
        acc items
  | If { then_clause; else_clause; _ } ->
      let acc = collect_labels acc then_clause in
      Option.fold ~none:acc ~some:(collect_labels acc) else_clause
  | While { body; _ } | DoWhile { body; _ } -> collect_labels acc body
  | For { body; _ } -> collect_labels acc body
  | Switch { body; _ } -> collect_labels acc body
  | Case (_, inner) | Default inner -> collect_labels acc inner
  | _ -> acc

let make_label_map (ctx : Context.t) body =
  let names = collect_labels [] body in
  let _, map =
    List.fold_left
      (fun (seen, map) (name, loc) ->
        if StringSet.mem name seen then
          Ast.error loc ("Duplicate label " ^ name);
        ( StringSet.add name seen,
          StringMap.add name (Unique_ids.make_named_temporary ctx.ids name) map ))
      (StringSet.empty, StringMap.empty)
      names
  in
  map

let rec resolve_statement (ctx : Context.t) ~label_map id_map s =
  match s.it with
  | Return exp ->
      { it = Return (Option.map (resolve_exp id_map) exp); loc = s.loc }
  | Expression exp ->
      { it = Expression (resolve_exp id_map exp); loc = s.loc }
  | If { condition; then_clause; else_clause } ->
      {
        it =
          If
            {
              condition = resolve_exp id_map condition;
              then_clause = resolve_statement ctx ~label_map id_map then_clause;
              else_clause =
                Option.map (resolve_statement ctx ~label_map id_map) else_clause;
            };
        loc = s.loc;
      }
  | While { condition; body; id } ->
      {
        it =
          While
            {
              condition = resolve_exp id_map condition;
              body = resolve_statement ctx ~label_map id_map body;
              id;
            };
        loc = s.loc;
      }
  | DoWhile { body; condition; id } ->
      {
        it =
          DoWhile
            {
              body = resolve_statement ctx ~label_map id_map body;
              condition = resolve_exp id_map condition;
              id;
            };
        loc = s.loc;
      }
  | For { init; condition; post; body; id } ->
      let new_variable_map = copy_identifier_map id_map in
      let id_map2, resolved_init = resolve_for_init ctx new_variable_map init in
      {
        it =
          For
            {
              init = resolved_init;
              condition = resolve_optional_exp id_map2 condition;
              post = resolve_optional_exp id_map2 post;
              body = resolve_statement ctx ~label_map id_map2 body;
              id;
            };
        loc = s.loc;
      }
  | Compound block ->
      let new_variable_map = copy_identifier_map id_map in
      {
        it = Compound (resolve_block ctx ~label_map new_variable_map block);
        loc = s.loc;
      }
  | Label (name, inner) ->
      {
        it =
          Label
            ( StringMap.find name label_map,
              resolve_statement ctx ~label_map id_map inner );
        loc = s.loc;
      }
  | Goto name -> (
      match StringMap.find_opt name label_map with
      | Some unique -> { it = Goto unique; loc = s.loc }
      | None -> Ast.error s.loc ("Use of undeclared label " ^ name))
  | Switch sw ->
      {
        it =
          Switch
            {
              sw with
              condition = resolve_exp id_map sw.condition;
              body = resolve_statement ctx ~label_map id_map sw.body;
            };
        loc = s.loc;
      }
  | Case (e, inner) ->
      {
        it =
          Case
            (resolve_exp id_map e, resolve_statement ctx ~label_map id_map inner);
        loc = s.loc;
      }
  | Default inner ->
      {
        it = Default (resolve_statement ctx ~label_map id_map inner);
        loc = s.loc;
      }
  | Null | Break _ | Continue _ -> s

and resolve_block_item (ctx : Context.t) ~label_map id_map = function
  | S s ->
      let resolved_s = resolve_statement ctx ~label_map id_map s in
      (id_map, S resolved_s)
  | D d ->
      let new_map, resolved_d = resolve_local_declaration ctx id_map d in
      (new_map, D resolved_d)

and resolve_block (ctx : Context.t) ~label_map id_map (Block items) =
  let _, resolved_items =
    List.fold_left_map (resolve_block_item ctx ~label_map) id_map items
  in
  Block resolved_items

and resolve_local_declaration (ctx : Context.t) id_map d =
  match d.it with
  | VarDecl var_id ->
      let new_map, resolved_var_id =
        resolve_local_var_declaration ctx id_map var_id
      in
      (new_map, { it = VarDecl resolved_var_id; loc = d.loc })
  | FunDecl ({ body = Some _; _ } as fd) ->
      Ast.error fd.loc "nested function definitions are not allowed"
  | FunDecl ({ storage_class = Some Static; _ } as fd) ->
      Ast.error fd.loc "static keyword not allowed on local function declaration"
  | FunDecl fd ->
      let new_map, resolved_fd = resolve_function_declaration ctx id_map fd in
      (new_map, { it = FunDecl resolved_fd; loc = d.loc })
  | StructDecl _ | TypedefDecl _ | EnumDecl _ -> (id_map, d)

and resolve_params (ctx : Context.t) id_map ~loc params =
  let resolve_param_helper new_map (param_name, t) =
    let new_map, unique_name =
      resolve_local_var_helper ctx new_map param_name None loc
    in
    (new_map, (unique_name, t))
  in
  List.fold_left_map resolve_param_helper id_map params

and resolve_function_declaration (ctx : Context.t) id_map fn =
  match StringMap.find_opt fn.name id_map with
  (* declaraed as variable not function, which do not have external linkage *)
  | Some { from_current_block = true; has_linkage = false; _ } ->
      Ast.error fn.loc "Duplicate declaration"
  | _ ->
      let new_entry =
        { unique_name = fn.name; from_current_block = true; has_linkage = true }
      in
      let new_map = StringMap.add fn.name new_entry id_map in
      let inner_map = copy_identifier_map new_map in
      let inner_map1, resolved_params =
        resolve_params ctx inner_map ~loc:fn.loc fn.params
      in
      let label_map =
        match fn.body with
        | Some block ->
            make_label_map ctx { it = Compound block; loc = fn.loc }
        | None -> StringMap.empty
      in
      let resolved_body =
        Option.map (resolve_block ctx ~label_map inner_map1) fn.body
      in
      (new_map, { fn with params = resolved_params; body = resolved_body })

let resolve_file_scope_variable_declaration id_map
    ({ name; _ } as vd : Ast.variable_declaration) =
  let new_map =
    StringMap.add name
      { unique_name = name; from_current_block = true; has_linkage = true }
      id_map
  in
  (new_map, vd)

let resolve_global_declaration (ctx : Context.t) id_map d =
  match d.it with
  | FunDecl fd ->
      let id_map1, fd = resolve_function_declaration ctx id_map fd in
      (id_map1, { it = FunDecl fd; loc = d.loc })
  | VarDecl vd ->
      let id_map1, resolved_vd =
        resolve_file_scope_variable_declaration id_map vd
      in
      (id_map1, { it = VarDecl resolved_vd; loc = d.loc })
  | StructDecl _ | TypedefDecl _ | EnumDecl _ -> (id_map, d)

let resolve (ctx : Context.t) (Program decls) =
  let _, resolved_decls =
    List.fold_left_map (resolve_global_declaration ctx) StringMap.empty decls
  in
  Program resolved_decls
