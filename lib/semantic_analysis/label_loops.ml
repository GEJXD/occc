open Ast

(* Labels the targets of break/continue (loops and switches) and lowers
   case/default labels to ordinary labels, collecting the switch dispatch
   table. [break] is the id of the nearest enclosing loop or switch;
   [continue] the id of the nearest enclosing loop (switches do not capture
   continue). *)

let rec label_statement (ctx : Context.t) ~break ~continue = function
  | Break _ -> (
      match break with
      | None -> failwith "Break outside of loop or switch"
      | Some id -> Break id)
  | Continue _ -> (
      match continue with
      | None -> failwith "Continue outside of loop"
      | Some id -> Continue id)
  | While while_loop ->
      let new_id = Unique_ids.make_label ctx.ids "while" in
      While
        {
          while_loop with
          body =
            label_statement ctx ~break:(Some new_id) ~continue:(Some new_id)
              while_loop.body;
          id = new_id;
        }
  | DoWhile do_loop ->
      let new_id = Unique_ids.make_label ctx.ids "do_while" in
      DoWhile
        {
          do_loop with
          body =
            label_statement ctx ~break:(Some new_id) ~continue:(Some new_id)
              do_loop.body;
          id = new_id;
        }
  | For for_loop ->
      let new_id = Unique_ids.make_label ctx.ids "for" in
      For
        {
          for_loop with
          body =
            label_statement ctx ~break:(Some new_id) ~continue:(Some new_id)
              for_loop.body;
          id = new_id;
        }
  | Switch sw ->
      let new_id = Unique_ids.make_label ctx.ids "switch" in
      let cases, default, body = collect_cases ctx sw.body in
      Switch
        {
          sw with
          body = label_statement ctx ~break:(Some new_id) ~continue body;
          id = new_id;
          cases;
          default;
        }
  | Compound block -> Compound (label_block ctx ~break ~continue block)
  | If if_statement ->
      If
        {
          if_statement with
          then_clause = label_statement ctx ~break ~continue if_statement.then_clause;
          else_clause =
            Option.map (label_statement ctx ~break ~continue)
              if_statement.else_clause;
        }
  | Label (name, s) -> Label (name, label_statement ctx ~break ~continue s)
  | Case _ -> failwith "Case label not within a switch statement"
  | Default _ -> failwith "Default label not within a switch statement"
  | (Null | Return _ | Expression _ | Goto _) as s -> s

(* Rewrite Case/Default nodes inside a switch body to Label nodes, collecting
   (value, label) pairs and the default target. Stops at nested switches,
   which own their own cases. *)
and collect_cases (ctx : Context.t) body =
  let cases = ref [] in
  let default = ref None in
  let seen_values = Hashtbl.create 8 in
  let rec go stmt =
    match stmt with
    | Case (e, s) ->
        let v =
          match Const_eval.eval ctx.types e with
          | Some (v, _) -> v
          | None -> failwith "Case label does not reduce to an integer constant"
        in
        if Hashtbl.mem seen_values v then
          failwith (Printf.sprintf "Duplicate case value %Ld" v);
        Hashtbl.replace seen_values v ();
        let label = Unique_ids.make_label ctx.ids "case" in
        cases := (v, label) :: !cases;
        Label (label, go s)
    | Default s ->
        if Option.is_some !default then
          failwith "Multiple default labels in switch";
        let label = Unique_ids.make_label ctx.ids "default" in
        default := Some label;
        Label (label, go s)
    | Switch _ -> stmt
    | Compound (Block items) -> Compound (Block (List.map go_item items))
    | If i ->
        If
          {
            i with
            then_clause = go i.then_clause;
            else_clause = Option.map go i.else_clause;
          }
    | While w -> While { w with body = go w.body }
    | DoWhile d -> DoWhile { d with body = go d.body }
    | For f -> For { f with body = go f.body }
    | Label (name, s) -> Label (name, go s)
    | (Null | Return _ | Expression _ | Break _ | Continue _ | Goto _) as s -> s
  and go_item = function S s -> S (go s) | D d -> D d in
  let body' = go body in
  (List.rev !cases, !default, body')

and label_block_item ctx ~break ~continue = function
  | S s -> S (label_statement ctx ~break ~continue s)
  | decl -> decl

and label_block ctx ~break ~continue (Block blk) =
  Block (List.map (label_block_item ctx ~break ~continue) blk)

let label_decl ctx = function
  | FunDecl fn ->
      FunDecl
        {
          fn with
          body = Option.map (label_block ctx ~break:None ~continue:None) fn.body;
        }
  | var_decl -> var_decl

let label_loops (ctx : Context.t) (Program decls) =
  Program (List.map (label_decl ctx) decls)