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

let rec check_lvalue = function
  | Var _ | Deref _ -> true
  | Dot (e, _) -> check_lvalue e
  | _ -> false

let rec resolve_exp id_map = function
  | Constant _ as c -> c
  | Cast (t, e) -> Cast (t, resolve_exp id_map e)
  | AddrOf e ->
      let e' = resolve_exp id_map e in
      if check_lvalue e' then AddrOf e'
      else
        failwith
          (Format.asprintf "Expected lvalue for address-of, found %a" pp_exp e')
  | Deref e -> Deref (resolve_exp id_map e)
  | StringLiteral _ as s -> s
  | Dot (e, member) -> Dot (resolve_exp id_map e, member)
  | SizeOfType _ as s -> s
  | SizeOfExp e -> SizeOfExp (resolve_exp id_map e)
  | Assignment (left, right) ->
      if check_lvalue left then
        Assignment (resolve_exp id_map left, resolve_exp id_map right)
      else
        failwith
          (Format.asprintf
             "Expected expression on left-hand side of assignment statement, \
              found %a"
             pp_exp left)
  | Var id -> begin
      (* id_map return a record, not a string *)
      try Var (StringMap.find id id_map).unique_name
      with Not_found -> failwith (Printf.sprintf "Undeclared variable %s" id)
    end
  | Unary (op, e) -> Unary (op, resolve_exp id_map e)
  | PreIncr e ->
      let e' = resolve_exp id_map e in
      if check_lvalue e' then PreIncr e'
      else
        failwith
          (Format.asprintf
             "Expected lvalue for prefix ++, found %a" pp_exp e')
  | PreDecr e ->
      let e' = resolve_exp id_map e in
      if check_lvalue e' then PreDecr e'
      else
        failwith
          (Format.asprintf
             "Expected lvalue for prefix --, found %a" pp_exp e')
  | PostIncr e ->
      let e' = resolve_exp id_map e in
      if check_lvalue e' then PostIncr e'
      else
        failwith
          (Format.asprintf
             "Expected lvalue for postfix ++, found %a" pp_exp e')
  | PostDecr e ->
      let e' = resolve_exp id_map e in
      if check_lvalue e' then PostDecr e'
      else
        failwith
          (Format.asprintf
             "Expected lvalue for postfix --, found %a" pp_exp e')
  | Binary (op, e1, e2) ->
      Binary (op, resolve_exp id_map e1, resolve_exp id_map e2)
  | Conditional { condition; then_result; else_result } ->
      Conditional
        {
          condition = resolve_exp id_map condition;
          then_result = resolve_exp id_map then_result;
          else_result = resolve_exp id_map else_result;
        }
  | CompoundAssign (op, left, right) ->
      if check_lvalue left then
        CompoundAssign (op, resolve_exp id_map left, resolve_exp id_map right)
      else
        failwith
          (Format.asprintf
             "Expected expression on left-hand side of assignment statement, \
              found %a"
             pp_exp left)
  (* The callee is an expression: a function name (direct call) or a
     function-pointer value (indirect call). *)
  | FunCall { f; args } ->
      FunCall
        { f = resolve_exp id_map f; args = List.map (resolve_exp id_map) args }

let resolve_optional_exp id_map = Option.map (resolve_exp id_map)

(* add new local variable to current scope *)
let resolve_local_var_helper (ctx : Context.t) id_map name storage_class =
  let _ =
    begin match StringMap.find_opt name id_map with
    | Some { from_current_block = true; has_linkage; _ } ->
        (* variable is stored in the map and was defined in the current block *)
        if not (has_linkage && storage_class = Some Extern) then
          failwith "Duplicate variable declaration"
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
    resolve_local_var_helper ctx id_map vd.name vd.storage_class
  in
  let resolved_init = Option.map (resolve_init new_map) vd.init in
  (new_map, { vd with name = unique_name; init = resolved_init })

let resolve_for_init (ctx : Context.t) id_map = function
  | InitExp e -> (id_map, InitExp (resolve_optional_exp id_map e))
  | InitDecl d ->
      let new_map, resolved_decl = resolve_local_var_declaration ctx id_map d in
      (new_map, InitDecl resolved_decl)

(* Labels have function scope: collect every label in a function body,
   reject duplicates, and assign each a unique name so labels from different
   functions cannot collide in the generated assembly. *)
let rec collect_labels acc = function
  | Label (name, s) -> collect_labels (name :: acc) s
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
  | Case (_, s) | Default s -> collect_labels acc s
  | _ -> acc

let make_label_map (ctx : Context.t) body =
  let names = collect_labels [] body in
  let _, map =
    List.fold_left
      (fun (seen, map) name ->
        if StringSet.mem name seen then
          failwith ("Duplicate label " ^ name);
        ( StringSet.add name seen,
          StringMap.add name (Unique_ids.make_named_temporary ctx.ids name) map ))
      (StringSet.empty, StringMap.empty)
      names
  in
  map

let rec resolve_statement (ctx : Context.t) ~label_map id_map = function
  | Return exp -> Return (Option.map (resolve_exp id_map) exp)
  | Expression exp -> Expression (resolve_exp id_map exp)
  | If { condition; then_clause; else_clause } ->
      If
        {
          condition = resolve_exp id_map condition;
          then_clause = resolve_statement ctx ~label_map id_map then_clause;
          else_clause =
            Option.map (resolve_statement ctx ~label_map id_map) else_clause;
        }
  | While { condition; body; id } ->
      While
        {
          condition = resolve_exp id_map condition;
          body = resolve_statement ctx ~label_map id_map body;
          id;
        }
  | DoWhile { body; condition; id } ->
      DoWhile
        {
          body = resolve_statement ctx ~label_map id_map body;
          condition = resolve_exp id_map condition;
          id;
        }
  | For { init; condition; post; body; id } ->
      let new_variable_map = copy_identifier_map id_map in
      let id_map2, resolved_init = resolve_for_init ctx new_variable_map init in
      For
        {
          init = resolved_init;
          condition = resolve_optional_exp id_map2 condition;
          post = resolve_optional_exp id_map2 post;
          body = resolve_statement ctx ~label_map id_map2 body;
          id;
        }
  | Compound block ->
      let new_variable_map = copy_identifier_map id_map in
      Compound (resolve_block ctx ~label_map new_variable_map block)
  | Label (name, s) ->
      Label
        ( StringMap.find name label_map,
          resolve_statement ctx ~label_map id_map s )
  | Goto name -> (
      match StringMap.find_opt name label_map with
      | Some unique -> Goto unique
      | None -> failwith ("Use of undeclared label " ^ name))
  | Switch sw ->
      Switch
        {
          sw with
          condition = resolve_exp id_map sw.condition;
          body = resolve_statement ctx ~label_map id_map sw.body;
        }
  | Case (e, s) ->
      Case (resolve_exp id_map e, resolve_statement ctx ~label_map id_map s)
  | Default s -> Default (resolve_statement ctx ~label_map id_map s)
  | (Null | Break _ | Continue _) as s -> s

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

and resolve_local_declaration (ctx : Context.t) id_map = function
  | VarDecl var_id ->
      let new_map, resolved_var_id =
        resolve_local_var_declaration ctx id_map var_id
      in
      (new_map, VarDecl resolved_var_id)
  | FunDecl { body = Some _; _ } ->
      failwith "nested function definitions are not allowed"
  | FunDecl { storage_class = Some Static; _ } ->
      failwith "static keyword not allowed on local function declaration"
  | FunDecl fd ->
      let new_map, resolved_fd = resolve_function_declaration ctx id_map fd in
      (new_map, FunDecl resolved_fd)
  | StructDecl _ as d -> (id_map, d)
  | TypedefDecl _ as d -> (id_map, d)
  | EnumDecl _ as d -> (id_map, d)

and resolve_params (ctx : Context.t) id_map =
  let resolve_param_helper new_map (param_name, t) =
    let new_map, unique_name =
      resolve_local_var_helper ctx new_map param_name None
    in
    (new_map, (unique_name, t))
  in
  List.fold_left_map resolve_param_helper id_map

and resolve_function_declaration (ctx : Context.t) id_map fn =
  match StringMap.find_opt fn.name id_map with
  (* declaraed as variable not function, which do not have external linkage *)
  | Some { from_current_block = true; has_linkage = false; _ } ->
      failwith "Duplicate declaration"
  | _ ->
      let new_entry =
        { unique_name = fn.name; from_current_block = true; has_linkage = true }
      in
      let new_map = StringMap.add fn.name new_entry id_map in
      let inner_map = copy_identifier_map new_map in
      let inner_map1, resolved_params =
        resolve_params ctx inner_map fn.params
      in
      let label_map =
        match fn.body with
        | Some block -> make_label_map ctx (Compound block)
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

let resolve_global_declaration (ctx : Context.t) id_map = function
  | FunDecl fd ->
      let id_map1, fd = resolve_function_declaration ctx id_map fd in
      (id_map1, FunDecl fd)
  | VarDecl vd ->
      let id_map1, resolved_vd =
        resolve_file_scope_variable_declaration id_map vd
      in
      (id_map1, VarDecl resolved_vd)
  | StructDecl _ as d -> (id_map, d)
  | TypedefDecl _ as d -> (id_map, d)
  | EnumDecl _ as d -> (id_map, d)

let resolve (ctx : Context.t) (Program decls) =
  let _, resolved_decls =
    List.fold_left_map (resolve_global_declaration ctx) StringMap.empty decls
  in
  Program resolved_decls