open Printf
open Ast

let rec print_indent indent =
  if indent > 0 then (
    printf "  ";
    print_indent (indent - 1))

let string_of_storage_class sc =
  match sc with
  | Some Static -> "static"
  | Some Extern -> "extern"
  | Some Typedef -> "typedef"
  | None -> ""

let print_unary_operator op =
  match op with
  | Complement -> "~"
  | Negate -> "-"
  | Not -> "!"
  | Plus -> "+"

let print_binary_operator op =
  match op with
  | Add -> "+"
  | Subtract -> "-"
  | Multiply -> "*"
  | Divide -> "/"
  | Mod -> "%"
  | BitAnd -> "&"
  | BitOr -> "|"
  | BitXor -> "^"
  | ShiftLeft -> "<<"
  | ShiftRight -> ">>"
  | And -> "&&"
  | Or -> "||"
  | Equal -> "=="
  | NotEqual -> "!="
  | LessThan -> "<"
  | LessOrEqual -> "<="
  | GreaterThan -> ">"
  | GreaterOrEqual -> ">="

let print_compound_operator op =
  match op with
  | AddAssign -> "+="
  | SubtractAssign -> "-="
  | MultiplyAssign -> "*="
  | DivideAssign -> "/="
  | ModAssign -> "%="
  | BitAndAssign -> "&="
  | BitOrAssign -> "|="
  | BitXorAssign -> "^="
  | ShiftLeftAssign -> "<<="
  | ShiftRightAssign -> ">>="

(* ========== Expression Printing ========== *)

let rec print_exp (ctx : Context.t) ?(indent = 0) exp =
  print_indent indent;
  match exp.it with
  | Constant (n, t) -> printf "Constant(%Ld:%s)\n" n (Types.to_string ctx.types t)
  | Cast (t, e) ->
      printf "Cast(%s,\n" (Types.to_string ctx.types t);
      print_exp ctx ~indent:(indent + 1) e;
      print_indent indent;
      printf ")\n"
  | Var name -> printf "Var(\"%s\")\n" name
  | AddrOf e ->
      printf "AddrOf(\n";
      print_exp ctx ~indent:(indent + 1) e;
      print_indent indent;
      printf ")\n"
  | Deref e ->
      printf "Deref(\n";
      print_exp ctx ~indent:(indent + 1) e;
      print_indent indent;
      printf ")\n"
  | StringLiteral s -> printf "StringLiteral(%S)\n" s
  | Dot (e, member) ->
      printf "Dot(%s,\n" member;
      print_exp ctx ~indent:(indent + 1) e;
      print_indent indent;
      printf ")\n"
  | SizeOfType t -> printf "SizeOfType(%s)\n" (Types.to_string ctx.types t)
  | SizeOfExp e ->
      printf "SizeOfExp(\n";
      print_exp ctx ~indent:(indent + 1) e;
      print_indent indent;
      printf ")\n"
  | Unary (op, operand) ->
      let op_str = print_unary_operator op in
      printf "Unary(%s,\n" op_str;
      print_exp ctx ~indent:(indent + 1) operand;
      print_indent indent;
      printf ")\n"
  | Binary (op, left, right) ->
      let op_str = print_binary_operator op in
      printf "Binary(%s,\n" op_str;
      print_exp ctx ~indent:(indent + 1) left;
      print_exp ctx ~indent:(indent + 1) right;
      print_indent indent;
      printf ")\n"
  | Assignment (lhs, rhs) ->
      printf "Assignment(\n";
      print_exp ctx ~indent:(indent + 1) lhs;
      print_exp ctx ~indent:(indent + 1) rhs;
      print_indent indent;
      printf ")\n"
  | CompoundAssign (op, lhs, rhs) ->
      let op_str = print_compound_operator op in
      printf "CompoundAssign(%s,\n" op_str;
      print_exp ctx ~indent:(indent + 1) lhs;
      print_exp ctx ~indent:(indent + 1) rhs;
      print_indent indent;
      printf ")\n"
  | Conditional { condition; then_result; else_result } ->
      printf "Conditional {\n";
      print_indent (indent + 1);
      printf "condition = \n";
      print_exp ctx ~indent:(indent + 2) condition;
      print_indent (indent + 1);
      printf "then_result = \n";
      print_exp ctx ~indent:(indent + 2) then_result;
      print_indent (indent + 1);
      printf "else_result = \n";
      print_exp ctx ~indent:(indent + 2) else_result;
      print_indent indent;
      printf "}\n"
  | FunCall { f; args } ->
      printf "FunctionCall {\n";
      print_indent (indent + 1);
      printf "f =\n";
      print_exp ctx ~indent:(indent + 2) f;
      print_indent (indent + 1);
      printf "args = [\n";
      List.iter (fun arg -> print_exp ctx ~indent:(indent + 2) arg) args;
      print_indent (indent + 1);
      printf "]\n";
      print_indent indent;
      printf "}\n"
  | PreIncr operand ->
      printf "PreIncr(++prefix,\n";
      print_exp ctx ~indent:(indent + 1) operand;
      print_indent indent;
      printf ")\n"
  | PreDecr operand ->
      printf "PreDecr(--prefix,\n";
      print_exp ctx ~indent:(indent + 1) operand;
      print_indent indent;
      printf ")\n"
  | PostIncr operand ->
      printf "PostIncr(postfix++,\n";
      print_exp ctx ~indent:(indent + 1) operand;
      print_indent indent;
      printf ")\n"
  | PostDecr operand ->
      printf "PostDecr(postfix--,\n";
      print_exp ctx ~indent:(indent + 1) operand;
      print_indent indent;
      printf ")\n"
  | Comma (e1, e2) ->
      printf "Comma(\n";
      print_exp ctx ~indent:(indent + 1) e1;
      print_exp ctx ~indent:(indent + 1) e2;
      print_indent indent;
      printf ")\n"

(* ========== Statement Printing ========== *)

and print_statement (ctx : Context.t) ?(indent = 0) stmt =
  print_indent indent;
  match stmt.it with
  | Return exp ->
      printf "Return(\n";
      (match exp with
      | Some e -> print_exp ctx ~indent:(indent + 1) e
      | None ->
          print_indent (indent + 1);
          printf "None\n");
      print_indent indent;
      printf ")\n"
  | Expression exp ->
      printf "Expression(\n";
      print_exp ctx ~indent:(indent + 1) exp;
      print_indent indent;
      printf ")\n"
  | If { condition; then_clause; else_clause } ->
      printf "If {\n";
      print_indent (indent + 1);
      printf "condition = \n";
      print_exp ctx ~indent:(indent + 2) condition;
      print_indent (indent + 1);
      printf "then_clause = \n";
      print_statement ctx ~indent:(indent + 2) then_clause;
      print_indent (indent + 1);
      printf "else_clause = ";
      (match else_clause with
      | Some else_stmt ->
          printf "\n";
          print_statement ctx ~indent:(indent + 2) else_stmt
      | None -> printf "None\n");
      print_indent indent;
      printf "}\n"
  | Compound block ->
      printf "Compound(\n";
      print_block ctx ~indent:(indent + 1) block;
      print_indent indent;
      printf ")\n"
  | Break label -> printf "Break(\"%s\")\n" label
  | Continue label -> printf "Continue(\"%s\")\n" label
  | While { condition; body; id } ->
      printf "While {\n";
      print_indent (indent + 1);
      printf "id = \"%s\";\n" id;
      print_indent (indent + 1);
      printf "condition = \n";
      print_exp ctx ~indent:(indent + 2) condition;
      print_indent (indent + 1);
      printf "body = \n";
      print_statement ctx ~indent:(indent + 2) body;
      print_indent indent;
      printf "}\n"
  | DoWhile { body; condition; id } ->
      printf "DoWhile {\n";
      print_indent (indent + 1);
      printf "id = \"%s\";\n" id;
      print_indent (indent + 1);
      printf "body = \n";
      print_statement ctx ~indent:(indent + 2) body;
      print_indent (indent + 1);
      printf "condition = \n";
      print_exp ctx ~indent:(indent + 2) condition;
      print_indent indent;
      printf "}\n"
  | For { init; condition; post; body; id } ->
      printf "For {\n";
      print_indent (indent + 1);
      printf "id = \"%s\";\n" id;
      print_indent (indent + 1);
      printf "init = ";
      (match init with
      | InitDecl ds ->
          printf "\n";
          List.iter
            (fun { name; init; storage_class; _ } ->
              print_indent (indent + 2);
              printf "InitDecl { name = \"%s\"; storage_class = %s; init = " name
                (string_of_storage_class storage_class);
              (match init with
              | Some e ->
                  printf "\n";
                  print_init ctx ~indent:(indent + 3) e;
                  print_indent (indent + 2);
                  printf "}"
              | None -> printf "None }");
              printf "\n")
            ds
      | InitExp opt_exp -> (
          match opt_exp with
          | Some e ->
              printf "\n";
              print_exp ctx ~indent:(indent + 2) e
          | None -> printf "None\n"));
      print_indent (indent + 1);
      printf "condition = ";
      (match condition with
      | Some e ->
          printf "\n";
          print_exp ctx ~indent:(indent + 2) e
      | None -> printf "None\n");
      print_indent (indent + 1);
      printf "post = ";
      (match post with
      | Some e ->
          printf "\n";
          print_exp ctx ~indent:(indent + 2) e
      | None -> printf "None\n");
      print_indent (indent + 1);
      printf "body = \n";
      print_statement ctx ~indent:(indent + 2) body;
      print_indent indent;
      printf "}\n"
  | Label (name, s) ->
      printf "Label(\"%s\",\n" name;
      print_statement ctx ~indent:(indent + 1) s;
      print_indent indent;
      printf ")\n"
  | Goto name -> printf "Goto(\"%s\")\n" name
  | Case (e, s) ->
      printf "Case(\n";
      print_exp ctx ~indent:(indent + 1) e;
      print_statement ctx ~indent:(indent + 1) s;
      print_indent indent;
      printf ")\n"
  | Default s ->
      printf "Default(\n";
      print_statement ctx ~indent:(indent + 1) s;
      print_indent indent;
      printf ")\n"
  | Switch { condition; body; id; cases; default } ->
      printf "Switch {\n";
      print_indent (indent + 1);
      printf "id = \"%s\";\n" id;
      print_indent (indent + 1);
      printf "cases = [%s];\n"
        (String.concat "; "
           (List.map (fun (v, l) -> sprintf "(%Ld, \"%s\")" v l) cases));
      print_indent (indent + 1);
      printf "default = %s;\n"
        (match default with Some l -> sprintf "\"%s\"" l | None -> "None");
      print_indent (indent + 1);
      printf "condition = \n";
      print_exp ctx ~indent:(indent + 2) condition;
      print_indent (indent + 1);
      printf "body = \n";
      print_statement ctx ~indent:(indent + 2) body;
      print_indent indent;
      printf "}\n"
  | Null -> printf "Null\n"

(* ========== Declaration & Block Printing ========== *)

and print_init (ctx : Context.t) ?(indent = 0) init =
  print_indent indent;
  match init with
  | SingleInit e ->
      printf "SingleInit(\n";
      print_exp ctx ~indent:(indent + 1) e;
      print_indent indent;
      printf ")\n"
  | CompoundInit inits ->
      printf "CompoundInit([\n";
      List.iter (fun i -> print_init ctx ~indent:(indent + 1) i) inits;
      print_indent indent;
      printf "])\n"

and print_declaration (ctx : Context.t) ?(indent = 0) decl =
  print_indent indent;
  match decl.it with
  | VarDecl { name; t; init; storage_class; _ } ->
      printf "VarDecl {\n";
      print_indent (indent + 1);
      printf "name = \"%s\";\n" name;
      print_indent (indent + 1);
      printf "type = %s;\n" (Types.to_string ctx.types t);
      print_indent (indent + 1);
      printf "storage_class = %s;\n" (string_of_storage_class storage_class);
      print_indent (indent + 1);
      printf "init = ";
      (match init with
      | Some e ->
          printf "\n";
          print_init ctx ~indent:(indent + 2) e
      | None -> printf "None\n");
      print_indent indent;
      printf "}\n"
  | FunDecl { name; ret_type; params; body; storage_class; _ } ->
      printf "FunDecl {\n";
      print_indent (indent + 1);
      printf "name = \"%s\";\n" name;
      print_indent (indent + 1);
      printf "return_type = %s;\n" (Types.to_string ctx.types ret_type);
      print_indent (indent + 1);
      printf "storage_class = %s;\n" (string_of_storage_class storage_class);
      print_indent (indent + 1);
      printf "params = [%s];\n"
        (String.concat "; "
           (List.map
              (fun (p, t) -> sprintf "\"%s\": %s" p (Types.to_string ctx.types t))
              params));
      print_indent (indent + 1);
      printf "body = ";
      (match body with
      | Some b ->
          printf "\n";
          print_block ctx ~indent:(indent + 2) b
      | None -> printf "None\n");
      print_indent indent;
      printf "}\n"
  | StructDecl (tag, members) ->
      printf "StructDecl %s { %s }\n" tag
        (String.concat "; "
           (List.map
              (fun (n, t) -> sprintf "%s: %s" n (Types.to_string ctx.types t))
              members))
  | TypedefDecl (name, t) ->
      printf "TypedefDecl %s = %s\n" name (Types.to_string ctx.types t)
  | EnumDecl tag ->
      printf "EnumDecl %s\n"
        (match tag with Some t -> t | None -> "<anonymous>")

and print_block_item (ctx : Context.t) ?(indent = 0) item =
  print_indent indent;
  match item with
  | S stmt ->
      printf "S(\n";
      print_statement ctx ~indent:(indent + 1) stmt;
      print_indent indent;
      printf ")\n"
  | D decl ->
      printf "D(\n";
      print_declaration ctx ~indent:(indent + 1) decl;
      print_indent indent;
      printf ")\n"

and print_block (ctx : Context.t) ?(indent = 0) (Block items) =
  print_indent indent;
  printf "Block([\n";
  List.iter (fun item -> print_block_item ctx ~indent:(indent + 1) item) items;
  print_indent indent;
  printf "])\n"

(* ========== Program Printing ========== *)

let print_program (ctx : Context.t) prog =
  match prog with
  | Program decls ->
      printf "Program([\n";
      List.iter (fun d -> print_declaration ctx ~indent:1 d) decls;
      printf "])\n"

(* ========== Inline Printing (for debugging) ========== *)

let rec print_exp_inline (ctx : Context.t) exp =
  match exp.it with
  | Constant (n, _) -> sprintf "%Ld" n
  | Cast (t, e) -> sprintf "(%s)%s" (Types.to_string ctx.types t) (print_exp_inline ctx e)
  | Var name -> name
  | AddrOf e -> sprintf "(&%s)" (print_exp_inline ctx e)
  | Deref e -> sprintf "(*%s)" (print_exp_inline ctx e)
  | StringLiteral s -> sprintf "%S" s
  | Dot (e, member) -> sprintf "(%s.%s)" (print_exp_inline ctx e) member
  | SizeOfType t -> sprintf "sizeof(%s)" (Types.to_string ctx.types t)
  | SizeOfExp e -> sprintf "sizeof(%s)" (print_exp_inline ctx e)
  | Unary (op, e) ->
      sprintf "(%s%s)" (print_unary_operator op) (print_exp_inline ctx e)
  | Binary (op, l, r) ->
      sprintf "(%s %s %s)" (print_exp_inline ctx l) (print_binary_operator op)
        (print_exp_inline ctx r)
  | Assignment (l, r) ->
      sprintf "(%s = %s)" (print_exp_inline ctx l) (print_exp_inline ctx r)
  | CompoundAssign (op, l, r) ->
      sprintf "(%s %s %s)" (print_exp_inline ctx l)
        (print_compound_operator op)
        (print_exp_inline ctx r)
  | Conditional { condition; then_result; else_result } ->
      sprintf "(%s ? %s : %s)"
        (print_exp_inline ctx condition)
        (print_exp_inline ctx then_result)
        (print_exp_inline ctx else_result)
  | FunCall { f; args } ->
      let args_str = String.concat ", " (List.map (print_exp_inline ctx) args) in
      sprintf "%s(%s)" (print_exp_inline ctx f) args_str
  | PreIncr e -> sprintf "(++%s)" (print_exp_inline ctx e)
  | PreDecr e -> sprintf "(--%s)" (print_exp_inline ctx e)
  | PostIncr e -> sprintf "(%s++)" (print_exp_inline ctx e)
  | PostDecr e -> sprintf "(%s--)" (print_exp_inline ctx e)
  | Comma (e1, e2) ->
      sprintf "(%s, %s)" (print_exp_inline ctx e1) (print_exp_inline ctx e2)

let rec init_inline (ctx : Context.t) init =
  match init with
  | SingleInit e -> print_exp_inline ctx e
  | CompoundInit inits ->
      sprintf "{%s}" (String.concat ", " (List.map (init_inline ctx) inits))

let rec print_statement_inline (ctx : Context.t) stmt =
  match stmt.it with
  | Return e -> (
      match e with
      | Some e -> sprintf "return %s;" (print_exp_inline ctx e)
      | None -> "return;")
  | Expression e -> sprintf "%s;" (print_exp_inline ctx e)
  | If { condition; then_clause; else_clause } ->
      let then_str = print_statement_inline ctx then_clause in
      let else_str =
        match else_clause with
        | Some e -> sprintf " else %s" (print_statement_inline ctx e)
        | None -> ""
      in
      sprintf "if (%s) %s%s" (print_exp_inline ctx condition) then_str else_str
  | Compound (Block items) ->
      let items_str =
        List.map
          (function
            | S s -> print_statement_inline ctx s
            | D decl -> (
                match decl.it with
                | VarDecl { name; init; storage_class; _ } -> (
                    let sc_str = string_of_storage_class storage_class in
                    let sc_prefix = if sc_str = "" then "" else sc_str ^ " " in
                    match init with
                    | Some e ->
                        sprintf "%s%s = %s;" sc_prefix name (init_inline ctx e)
                    | None -> sprintf "%s%s;" sc_prefix name)
                | FunDecl _ -> "/* function declaration */"
                | StructDecl _ -> "/* struct declaration */"
                | TypedefDecl _ -> "/* typedef */"
                | EnumDecl _ -> "/* enum declaration */"))
          items
      in
      sprintf "{ %s }" (String.concat " " items_str)
  | Break lbl -> sprintf "break %s;" lbl
  | Continue lbl -> sprintf "continue %s;" lbl
  | While { condition; body; id } ->
      sprintf "while (%s) %s /* id=%s */"
        (print_exp_inline ctx condition)
        (print_statement_inline ctx body)
        id
  | DoWhile { body; condition; id } ->
      sprintf "do %s while (%s); /* id=%s */"
        (print_statement_inline ctx body)
        (print_exp_inline ctx condition)
        id
  | For { init; condition; post; body; id } ->
      let init_str =
        match init with
        | InitDecl ds ->
            String.concat ", "
              (List.map
                 (fun { name; init; storage_class; _ } ->
                   let sc_str = string_of_storage_class storage_class in
                   let sc_prefix = if sc_str = "" then "" else sc_str ^ " " in
                   match init with
                   | Some e -> sprintf "%s%s = %s" sc_prefix name (init_inline ctx e)
                   | None -> sprintf "%s%s" sc_prefix name)
                 ds)
        | InitExp (Some e) -> print_exp_inline ctx e
        | InitExp None -> ""
      in
      let cond_str =
        match condition with Some e -> print_exp_inline ctx e | None -> ""
      in
      let post_str =
        match post with Some e -> print_exp_inline ctx e | None -> ""
      in
      sprintf "for (%s; %s; %s) %s /* id=%s */" init_str cond_str post_str
        (print_statement_inline ctx body)
        id
  | Label (name, s) -> sprintf "%s: %s" name (print_statement_inline ctx s)
  | Goto name -> sprintf "goto %s;" name
  | Case (e, s) ->
      sprintf "case %s: %s" (print_exp_inline ctx e) (print_statement_inline ctx s)
  | Default s -> sprintf "default: %s" (print_statement_inline ctx s)
  | Switch { condition; body; _ } ->
      sprintf "switch (%s) %s" (print_exp_inline ctx condition)
        (print_statement_inline ctx body)
  | Null -> ";"
