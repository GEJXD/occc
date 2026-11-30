open Ast

(* Labels the targets of break/continue (loops and switches) and lowers
   case/default labels to ordinary labels, collecting the switch dispatch
   table. [break] is the id of the nearest enclosing loop or switch;
   [continue] the id of the nearest enclosing loop (switches do not capture
   continue). *)

let rec label_statement (ctx : Context.t) ~break ~continue s =
  match s.it with
  | Break _ -> (
      match break with
      | None -> Ast.error s.loc "Break outside of loop or switch"
      | Some id -> { it = Break id; loc = s.loc })
  | Continue _ -> (
      match continue with
      | None -> Ast.error s.loc "Continue outside of loop"
      | Some id -> { it = Continue id; loc = s.loc })
  | While while_loop ->
      let new_id = Unique_ids.make_label ctx.ids "while" in
      {
        it =
          While
            {
              while_loop with
              body =
                label_statement ctx ~break:(Some new_id) ~continue:(Some new_id)
                  while_loop.body;
              id = new_id;
            };
        loc = s.loc;
      }
  | DoWhile do_loop ->
      let new_id = Unique_ids.make_label ctx.ids "do_while" in
      {
        it =
          DoWhile
            {
              do_loop with
              body =
                label_statement ctx ~break:(Some new_id) ~continue:(Some new_id)
                  do_loop.body;
              id = new_id;
            };
        loc = s.loc;
      }
  | For for_loop ->
      let new_id = Unique_ids.make_label ctx.ids "for" in
      {
        it =
          For
            {
              for_loop with
              body =
                label_statement ctx ~break:(Some new_id) ~continue:(Some new_id)
                  for_loop.body;
              id = new_id;
            };
        loc = s.loc;
      }
  | Switch sw ->
      let new_id = Unique_ids.make_label ctx.ids "switch" in
      let cases, default, body = collect_cases ctx sw.body in
      {
        it =
          Switch
            {
              sw with
              body = label_statement ctx ~break:(Some new_id) ~continue body;
              id = new_id;
              cases;
              default;
            };
        loc = s.loc;
      }
  | Compound block ->
      { it = Compound (label_block ctx ~break ~continue block); loc = s.loc }
  | If if_statement ->
      {
        it =
          If
            {
              if_statement with
              then_clause =
                label_statement ctx ~break ~continue if_statement.then_clause;
              else_clause =
                Option.map (label_statement ctx ~break ~continue)
                  if_statement.else_clause;
            };
        loc = s.loc;
      }
  | Label (name, sub) ->
      { it = Label (name, label_statement ctx ~break ~continue sub); loc = s.loc }
  | Case _ -> Ast.error s.loc "Case label not within a switch statement"
  | Default _ -> Ast.error s.loc "Default label not within a switch statement"
  | Null | Return _ | Expression _ | Goto _ -> s

(* Rewrite Case/Default nodes inside a switch body to Label nodes, collecting
   (value, label) pairs and the default target. Stops at nested switches,
   which own their own cases. *)
and collect_cases (ctx : Context.t) body =
  let cases = ref [] in
  let default = ref None in
  let seen_values = Hashtbl.create 8 in
  let rec go stmt =
    match stmt.it with
    | Case (e, s) ->
        let v =
          match Const_eval.eval ctx.types e with
          | Some (v, _) -> v
          | None ->
              Ast.error e.loc
                "Case label does not reduce to an integer constant"
        in
        if Hashtbl.mem seen_values v then
          Ast.error stmt.loc (Printf.sprintf "Duplicate case value %Ld" v);
        Hashtbl.replace seen_values v ();
        let label = Unique_ids.make_label ctx.ids "case" in
        cases := (v, label) :: !cases;
        { it = Label (label, go s); loc = stmt.loc }
    | Default s ->
        if Option.is_some !default then
          Ast.error stmt.loc "Multiple default labels in switch";
        let label = Unique_ids.make_label ctx.ids "default" in
        default := Some label;
        { it = Label (label, go s); loc = stmt.loc }
    | Switch _ -> stmt
    | Compound (Block items) ->
        { it = Compound (Block (List.map go_item items)); loc = stmt.loc }
    | If i ->
        {
          it =
            If
              {
                i with
                then_clause = go i.then_clause;
                else_clause = Option.map go i.else_clause;
              };
          loc = stmt.loc;
        }
    | While w -> { it = While { w with body = go w.body }; loc = stmt.loc }
    | DoWhile d -> { it = DoWhile { d with body = go d.body }; loc = stmt.loc }
    | For f -> { it = For { f with body = go f.body }; loc = stmt.loc }
    | Label (name, s) -> { it = Label (name, go s); loc = stmt.loc }
    | Null | Return _ | Expression _ | Break _ | Continue _ | Goto _ -> stmt
  and go_item = function S s -> S (go s) | D d -> D d in
  let body' = go body in
  (List.rev !cases, !default, body')

and label_block_item ctx ~break ~continue = function
  | S s -> S (label_statement ctx ~break ~continue s)
  | decl -> decl

and label_block ctx ~break ~continue (Block blk) =
  Block (List.map (label_block_item ctx ~break ~continue) blk)

let label_decl ctx d =
  match d.it with
  | FunDecl fn ->
      {
        it =
          FunDecl
            {
              fn with
              body =
                Option.map (label_block ctx ~break:None ~continue:None) fn.body;
            };
        loc = d.loc;
      }
  | _ -> d

let label_loops (ctx : Context.t) (Program decls) =
  Program (List.map (label_decl ctx) decls)
