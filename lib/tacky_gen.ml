module T = struct
  include Tacky
end

let break_label id = "break." ^ id
let continue_label id = "continue." ^ id

let convert_op = function
  | Ast.Complement -> T.Complement
  | Ast.Negate -> T.Negate
  | Ast.Not -> T.Not
  | Ast.Plus -> failwith "Internal error: unary plus lowered away"

let convert_binop = function
  | Ast.Add -> T.Add
  | Ast.Subtract -> T.Subtract
  | Ast.Multiply -> T.Multiply
  | Ast.Divide -> T.Divide
  | Ast.Mod -> T.Mod
  | Ast.BitAnd -> T.BitAnd
  | Ast.BitOr -> T.BitOr
  | Ast.BitXor -> T.BitXor
  | Ast.ShiftLeft -> T.ShiftLeft
  | Ast.ShiftRight -> T.ShiftRight
  | Ast.Equal -> T.Equal
  | Ast.NotEqual -> T.NotEqual
  | Ast.LessThan -> T.LessThan
  | Ast.LessOrEqual -> T.LessOrEqual
  | Ast.GreaterThan -> T.GreaterThan
  | Ast.GreaterOrEqual -> T.GreaterOrEqual
  | Ast.And | Ast.Or ->
      failwith "Internal error. cannot convert these directly to TACKY binops"

let convert_comop = function
  | Ast.AddAssign -> T.Add
  | Ast.SubtractAssign -> T.Subtract
  | Ast.MultiplyAssign -> T.Multiply
  | Ast.DivideAssign -> T.Divide
  | Ast.ModAssign -> T.Mod
  | Ast.BitAndAssign -> T.BitAnd
  | Ast.BitOrAssign -> T.BitOr
  | Ast.BitXorAssign -> T.BitXor
  | Ast.ShiftLeftAssign -> T.ShiftLeft
  | Ast.ShiftRightAssign -> T.ShiftRight

(* Every temporary is registered in the symbol table so later passes can
   look up its type. *)
let make_temp t =
  let name = Unique_ids.make_temporary () in
  Symbols.add_automatic_var name ~t;
  T.Var name

let val_type = T.type_of_val
let is_pointer = function Types.Pointer _ -> true | _ -> false
let pointee = function
  | Types.Pointer t -> t
  | _ -> failwith "Internal error: not a pointer type"

(* Lower a conversion. Same-size conversions keep the bit pattern and only
   reinterpret it, so they are plain copies to a value of the target type. *)
let emit_conversion src dst_t =
  let src_t = val_type src in
  if src_t = dst_t then ([], src)
  else
    let dst = make_temp dst_t in
    let instr =
      if Types.size src_t = Types.size dst_t then T.Copy { src; dst }
      else if Types.size src_t > Types.size dst_t then T.Truncate { src; dst }
      else if Types.is_signed src_t then T.SignExtend { src; dst }
      else T.ZeroExtend { src; dst }
    in
    ([ instr ], dst)

(* An lvalue lowers to a place: a variable directly, or memory addressed by
   a pointer value. The place is computed once so side effects in the
   address expression happen exactly once. *)
type place = Direct of string | Indirect of T.tacky_val

let rec emit_place = function
  | Ast.Var v -> ([], Direct v)
  | Ast.Deref p ->
      let instrs, pv = emit_tacky_for_exp p in
      (instrs, Indirect pv)
  | Ast.Dot (e, member) ->
      let instrs, place = emit_base_place e in
      let et = Typecheck.get_type e in
      let tag =
        match et with
        | Types.Structure tag -> tag
        | _ -> failwith "Internal error: member access on non-struct"
      in
      let m =
        match Typecheck.struct_member tag member with
        | Some m -> m
        | None -> failwith "Internal error: unknown struct member"
      in
      let offset_val =
        T.Constant (Int64.of_int m.Types.member_offset, Types.Long)
      in
      let addr = make_temp (Types.Pointer m.Types.member_type) in
      (match place with
      | Direct v ->
          Symbols.mark_address_taken v;
          let base = make_temp (Types.Pointer et) in
          ( instrs
            @ [
                T.AddrOf { src = v; dst = base };
                T.AddPtr { ptr = base; index = offset_val; scale = 1; dst = addr };
              ],
            Indirect addr )
      | Indirect pv ->
          ( instrs
            @ [ T.AddPtr { ptr = pv; index = offset_val; scale = 1; dst = addr } ],
            Indirect addr ))
  | _ -> failwith "Internal Error: bad lvalue"

and emit_base_place e =
  match e with
  | Ast.Var _ | Ast.Deref _ | Ast.Dot _ -> emit_place e
  | _ ->
      (* rvalue aggregate (e.g. a struct-returning call): materialize it *)
      let instrs, v = emit_tacky_for_exp e in
      (match v with
      | T.Var name -> (instrs, Direct name)
      | _ -> failwith "Internal error: expected an aggregate value")

and read_place place t =
  if Types.is_aggregate t then
    let name = Unique_ids.make_temporary () in
    Symbols.add_automatic_var name ~t;
    (copy_struct t place (Direct name), T.Var name)
  else
    match place with
    | Direct v -> ([], T.Var v)
    | Indirect pv ->
        let dst = make_temp t in
        ([ T.Load { src = pv; dst } ], dst)

and write_place place src =
  match src with
  | T.Var name when Types.is_aggregate (val_type src) ->
      copy_struct (val_type src) (Direct name) place
  | _ -> (
      match place with
      | Direct v -> [ T.Copy { src; dst = T.Var v } ]
      | Indirect pv -> [ T.Store { src; dst = pv } ])

(* The address of a place, as a pointer value. *)
and place_address place t =
  match place with
  | Direct v ->
      Symbols.mark_address_taken v;
      let dst = make_temp (Types.Pointer t) in
      ([ T.AddrOf { src = v; dst } ], dst)
  | Indirect pv -> ([], pv)

(* Decompose a byte count into naturally-sized chunks (8/4/2/1). *)
and chunk_sizes size =
  let rec go n acc =
    if n >= 8 then go (n - 8) ((8, Types.Long) :: acc)
    else if n >= 4 then go (n - 4) ((4, Types.Int) :: acc)
    else if n >= 2 then go (n - 2) ((2, Types.Short) :: acc)
    else if n >= 1 then go (n - 1) ((1, Types.Char) :: acc)
    else List.rev acc
  in
  go size []

(* Copy an aggregate between two places, chunk by chunk. *)
and copy_struct t src_place dst_place =
  let size = Types.size t in
  let si, src_addr = place_address src_place t in
  let di, dst_addr = place_address dst_place t in
  let instrs = ref (si @ di) in
  let offset = ref 0 in
  List.iter
    (fun (chunk, chunk_t) ->
      let off_val = T.Constant (Int64.of_int !offset, Types.Long) in
      let sp = make_temp (Types.Pointer chunk_t) in
      let dp = make_temp (Types.Pointer chunk_t) in
      let tmp = make_temp chunk_t in
      instrs :=
        !instrs
        @ [
            T.AddPtr { ptr = src_addr; index = off_val; scale = 1; dst = sp };
            T.AddPtr { ptr = dst_addr; index = off_val; scale = 1; dst = dp };
            T.Load { src = sp; dst = tmp };
            T.Store { src = tmp; dst = dp };
          ];
      offset := !offset + chunk)
    (chunk_sizes size);
  !instrs

(* The place of a sub-object at [offset] within the object at [place]. *)
and offset_subplace place place_t offset sub_t =
  let instrs, addr = place_address place place_t in
  let dst = make_temp (Types.Pointer sub_t) in
  ( instrs
    @ [
        T.AddPtr
          {
            ptr = addr;
            index = T.Constant (Int64.of_int offset, Types.Long);
            scale = 1;
            dst;
          };
      ],
    Indirect dst )

(* return a T.instruction list * T.Var, means (instr_lst, result) *)
and emit_tacky_for_exp = function
  | Ast.Constant (v, t) -> ([], T.Constant (v, t))
  | Ast.Cast (t, e) ->
      (match Typecheck.get_type e with
      | Types.Array (elem, _) when t = Types.Pointer elem ->
          (* array-to-pointer decay: the array's address *)
          let instrs, place = emit_place e in
          (match place with
          | Direct v ->
              Symbols.mark_address_taken v;
              let dst = make_temp t in
              (instrs @ [ T.AddrOf { src = v; dst } ], dst)
          | Indirect pv ->
              let dst = make_temp t in
              (instrs @ [ T.Copy { src = pv; dst } ], dst))
      | Types.FunType _ when t = Types.Pointer (Typecheck.get_type e) ->
          (* function-to-pointer decay: the function's address *)
          emit_tacky_for_exp (Ast.AddrOf e)
      | _ ->
          let instrs, v = emit_tacky_for_exp e in
          let conv_instrs, v' = emit_conversion v t in
          (instrs @ conv_instrs, v'))
  | Ast.Var v -> ([], T.Var v)
  | Ast.AddrOf (Ast.Var v) ->
      let vt = val_type (T.Var v) in
      if not (Types.is_funtype vt) then Symbols.mark_address_taken v;
      let dst = make_temp (Types.Pointer vt) in
      ([ T.AddrOf { src = v; dst } ], dst)
  | Ast.AddrOf (Ast.Deref p) ->
      (* &*p is just p *)
      emit_tacky_for_exp p
  | Ast.AddrOf (Ast.Dot (e, member)) ->
      let instrs, place = emit_place (Ast.Dot (e, member)) in
      (match place with
      | Indirect pv -> (instrs, pv)
      | Direct _ -> failwith "Internal error: member address not indirect")
  | Ast.AddrOf _ -> failwith "Internal Error: address-of requires lvalue"
  | Ast.Deref p ->
      let instrs, pv = emit_tacky_for_exp p in
      let t = pointee (val_type pv) in
      if Types.is_funtype t then
        (* dereferencing a function pointer yields a function designator,
           whose value is the pointer itself; nothing to load *)
        (instrs, pv)
      else
        let read_instrs, v = read_place (Indirect pv) t in
        (instrs @ read_instrs, v)
  | Ast.Dot (e, member) ->
      let instrs, place = emit_place (Ast.Dot (e, member)) in
      let t = Typecheck.get_type (Ast.Dot (e, member)) in
      let read_instrs, v = read_place place t in
      (instrs @ read_instrs, v)
  | Ast.StringLiteral _ ->
      failwith "Internal error: string literal not lowered by typecheck"
  | Ast.SizeOfType _ | Ast.SizeOfExp _ ->
      failwith "Internal error: sizeof not folded by typecheck"
  | Ast.Unary (op, inner) -> emit_unary_expression op inner
  | Ast.Binary (Ast.And, e1, e2) -> emit_and_expression e1 e2
  | Ast.Binary (Ast.Or, e1, e2) -> emit_or_expressiont e1 e2
  | Ast.Binary (op, e1, e2) -> emit_binary_expression op e1 e2
  | Ast.Assignment (lhs, rhs) ->
      let place_instrs, place = emit_place lhs in
      let rhs_instructions, rhs_result = emit_tacky_for_exp rhs in
      ( place_instrs @ rhs_instructions @ write_place place rhs_result,
        rhs_result )
  | Ast.CompoundAssign (op, lhs, rhs) ->
      emit_compound_assignment_expression op lhs rhs
  | Ast.PreIncr lv ->
      emit_compound_assignment_expression Ast.AddAssign lv
        (Ast.Constant (1L, Types.Int))
  | Ast.PreDecr lv ->
      emit_compound_assignment_expression Ast.SubtractAssign lv
        (Ast.Constant (1L, Types.Int))
  | Ast.PostIncr lv -> emit_post_incr_decr Ast.AddAssign lv
  | Ast.PostDecr lv -> emit_post_incr_decr Ast.SubtractAssign lv
  | Ast.Conditional { condition; then_result; else_result } ->
      emit_conditional_expression condition then_result else_result
  | Ast.FunCall { f; args } -> emit_fun_call f args

and emit_unary_expression op inner =
  if op = Ast.Plus then (* promotion cast already inserted *)
    emit_tacky_for_exp inner
  else
    let eval_inner, v = emit_tacky_for_exp inner in
    let t = if op = Ast.Not then Types.Int else val_type v in
    let dst = make_temp t in
    let tacky_node = T.Unary { op = convert_op op; src = v; dst } in
    (eval_inner @ [ tacky_node ], dst)

(* give up to write tail recursive T_T *)
and emit_binary_expression op e1 e2 =
  let eval_v1, v1 = emit_tacky_for_exp e1 in
  let eval_v2, v2 = emit_tacky_for_exp e2 in
  let t1 = val_type v1 and t2 = val_type v2 in
  let tacky_op = convert_binop op in
  match tacky_op with
  | T.Add when is_pointer t1 || is_pointer t2 ->
      let ptr, index, ptr_t =
        if is_pointer t1 then (v1, v2, t1) else (v2, v1, t2)
      in
      let dst = make_temp ptr_t in
      ( eval_v1 @ eval_v2
        @ [ T.AddPtr { ptr; index; scale = Types.size (pointee ptr_t); dst } ],
        dst )
  | T.Subtract when is_pointer t1 && is_pointer t2 ->
      (* pointer difference: byte distance divided by the pointee size *)
      let diff = make_temp Types.Long in
      let dst = make_temp Types.Long in
      let scale = Int64.of_int (Types.size (pointee t1)) in
      ( eval_v1 @ eval_v2
        @ [
            T.Binary { op = T.Subtract; src1 = v1; src2 = v2; dst = diff };
            T.Binary
              {
                op = T.Divide;
                src1 = diff;
                src2 = T.Constant (scale, Types.Long);
                dst;
              };
          ],
        dst )
  | T.Subtract when is_pointer t1 ->
      let neg = make_temp Types.Long in
      let dst = make_temp t1 in
      ( eval_v1 @ eval_v2
        @ [
            T.Unary { op = T.Negate; src = v2; dst = neg };
            T.AddPtr
              { ptr = v1; index = neg; scale = Types.size (pointee t1); dst };
          ],
        dst )
  | _ ->
      (* operands already share the common type (shifts: the left operand's
         type); comparisons yield int *)
      let t =
        if Const_eval.is_comparison op then Types.Int else val_type v1
      in
      let dst = make_temp t in
      let tacky_node =
        T.Binary { op = tacky_op; src1 = v1; src2 = v2; dst }
      in
      (eval_v1 @ eval_v2 @ [ tacky_node ], dst)

and emit_and_expression e1 e2 =
  let eval_v1, v1 = emit_tacky_for_exp e1 in
  let eval_v2, v2 = emit_tacky_for_exp e2 in
  let false_label = Unique_ids.make_label "and_false" in
  let end_label = Unique_ids.make_label "and_end" in
  let dst = make_temp Types.Int in
  let instr_lst =
    eval_v1
    @ [ T.JumpIfZero (v1, false_label) ]
    @ eval_v2
    @ [
        T.JumpIfZero (v2, false_label);
        T.Copy { src = T.Constant (1L, Types.Int); dst };
        T.Jump end_label;
        T.Label false_label;
        T.Copy { src = T.Constant (0L, Types.Int); dst };
        T.Label end_label;
      ]
  in
  (instr_lst, dst)

and emit_or_expressiont e1 e2 =
  let eval_v1, v1 = emit_tacky_for_exp e1 in
  let eval_v2, v2 = emit_tacky_for_exp e2 in
  let false_label = Unique_ids.make_label "or_false" in
  let end_label = Unique_ids.make_label "or_end" in
  let dst = make_temp Types.Int in
  let instr_lst =
    eval_v1
    @ [ T.JumpIfNotZero (v1, false_label) ]
    @ eval_v2
    @ [
        T.JumpIfNotZero (v2, false_label);
        T.Copy { src = T.Constant (0L, Types.Int); dst };
        T.Jump end_label;
        T.Label false_label;
        T.Copy { src = T.Constant (1L, Types.Int); dst };
        T.Label end_label;
      ]
  in
  (instr_lst, dst)

and emit_compound_assignment_expression op lhs rhs =
  let place_instrs, place = emit_place lhs in
  let rhs_instructions, rhs_result = emit_tacky_for_exp rhs in
  let instrs, result =
    emit_compound_core op place (Typecheck.get_type lhs) rhs_instructions
      rhs_result
  in
  (place_instrs @ instrs, result)

(* x op= y on an already-lowered place: pointers use scaled addition;
   integers promote, compute at the common type (for shifts, the promoted
   left type), convert the result back to x's type, store. *)
and emit_compound_core op place lt rhs_instructions rhs_result =
  if is_pointer lt then begin
    let load_instrs, ptr_val = read_place place lt in
    let scale = Types.size (pointee lt) in
    let neg_instrs, index =
      if op = Ast.SubtractAssign then
        let neg = make_temp Types.Long in
        ([ T.Unary { op = T.Negate; src = rhs_result; dst = neg } ], neg)
      else ([], rhs_result)
    in
    let dst = make_temp lt in
    let add_instr = T.AddPtr { ptr = ptr_val; index; scale; dst } in
    ( rhs_instructions @ load_instrs @ neg_instrs @ [ add_instr ]
      @ write_place place dst,
      dst )
  end
  else
    let load_instrs, lhs_val = read_place place lt in
    let is_shift =
      match op with
      | Ast.ShiftLeftAssign | Ast.ShiftRightAssign -> true
      | _ -> false
    in
    let compute_t =
      if is_shift then Types.promote lt
      else Types.common_type lt (val_type rhs_result)
    in
    let lhs_instrs, lhs_val = emit_conversion lhs_val compute_t in
    let rhs_instrs, rhs_val =
      if is_shift then ([], rhs_result)
      else emit_conversion rhs_result compute_t
    in
    let tmp = make_temp compute_t in
    let binary_instr =
      T.Binary
        { op = convert_comop op; src1 = lhs_val; src2 = rhs_val; dst = tmp }
    in
    let conv_instrs, result = emit_conversion tmp lt in
    ( rhs_instructions @ load_instrs @ lhs_instrs @ rhs_instrs @ [ binary_instr ]
      @ conv_instrs @ write_place place result,
      result )

and emit_post_incr_decr op lv =
  let lt = Typecheck.get_type lv in
  let place_instrs, place = emit_place lv in
  let load_instrs, cur = read_place place lt in
  let old = make_temp lt in
  let instrs, _ =
    emit_compound_core op place lt [] (T.Constant (1L, Types.Int))
  in
  ( place_instrs @ load_instrs
    @ (T.Copy { src = cur; dst = old } :: instrs),
    old )

and emit_conditional_expression condition then_result else_result =
  let eval_cond, c = emit_tacky_for_exp condition in
  let eval_v1, v1 = emit_tacky_for_exp then_result in
  let eval_v2, v2 = emit_tacky_for_exp else_result in
  let e2_label = Unique_ids.make_label "conditional_else" in
  let end_label = Unique_ids.make_label "conditional_end" in
  (* both branches were cast to their common type *)
  let t = val_type v1 in
  let dst_name = Unique_ids.make_temporary () in
  Symbols.add_automatic_var dst_name ~t;
  let dst = T.Var dst_name in
  let instr_lst =
    eval_cond
    @ (T.JumpIfZero (c, e2_label) :: eval_v1)
    @ write_place (Direct dst_name) v1
    @ (T.Jump end_label :: T.Label e2_label :: eval_v2)
    @ write_place (Direct dst_name) v2
    @ [ T.Label end_label ]
  in
  (instr_lst, dst)

and emit_fun_call f args =
  let f_instrs, f_val = emit_tacky_for_exp f in
  let ret_t =
    match val_type f_val with
    | Types.FunType { ret_type; _ } -> ret_type
    | Types.Pointer (Types.FunType { ret_type; _ }) -> ret_type
    | _ -> failwith "Internal error: calling a non-function"
  in
  let dst = make_temp ret_t in
  let arg_instructions, arg_vals =
    List.split (List.map emit_tacky_for_exp args)
  in
  let instructions =
    f_instrs @ List.flatten arg_instructions
    @ [ T.FunCall { f = f_val; args = arg_vals; dst } ]
  in
  (instructions, dst)

(* return a instructions list. for now statement only have Return
   instruction. *)
let rec emit_tacky_for_statement = function
  | Ast.Return None -> [ T.Return None ]
  | Ast.Return (Some exp) ->
      let eval_exp, result = emit_tacky_for_exp exp in
      eval_exp @ [ T.Return (Some result) ]
  | Ast.Expression exp ->
      let eval_exp, _ = emit_tacky_for_exp exp in
      eval_exp
  | Ast.If { condition; then_clause; else_clause } ->
      emit_tacky_for_if_statement condition then_clause else_clause
  | Ast.Compound (Block items) ->
      List.concat_map emit_tacky_for_block_item items
  (* breaks and continues in same loop are have same label so break_label will
     have same label in both Ast.Break and Ast.DoWhile *)
  | Ast.Break id -> [ T.Jump (break_label id) ]
  | Ast.Continue id -> [ T.Jump (continue_label id) ]
  | Ast.DoWhile { body; condition; id } ->
      emit_tacky_for_do_loop body condition id
  | Ast.While { condition; body; id } ->
      emit_tacky_for_while_loop condition body id
  | Ast.For { init; condition; post; body; id } ->
      emit_tacky_for_for_loop init condition post body id
  | Ast.Label (name, s) -> T.Label name :: emit_tacky_for_statement s
  | Ast.Goto name -> [ T.Jump name ]
  | Ast.Switch { condition; body; id; cases; default } ->
      emit_tacky_for_switch condition body id cases default
  | Ast.Case _ | Ast.Default _ ->
      failwith "Internal error: case/default not lowered to labels"
  | Ast.Null -> []

and emit_tacky_for_block_item = function
  | Ast.S s -> emit_tacky_for_statement s
  | Ast.D d -> emit_local_declaration d

and emit_local_declaration = function
  | Ast.VarDecl { storage_class = Some _; _ } -> []
  | Ast.VarDecl s -> emit_var_declaration s
  (* there are only can have function declarations in block. *)
  | Ast.FunDecl _ -> []
  | Ast.StructDecl _ -> []
  | Ast.TypedefDecl _ -> []
  | Ast.EnumDecl _ -> []

and emit_var_declaration = function
  | Ast.{ name; t; init = Some init; _ } -> emit_init (Direct name) t init
  (* no instructions for a declaration without an initializer *)
  | Ast.{ init = None; _ } -> []

(* Lower an initializer to stores into the object at [place]. *)
and emit_init place t init =
  match init with
  | Ast.SingleInit e ->
      let instrs, v = emit_tacky_for_exp e in
      instrs @ write_place place v
  | Ast.CompoundInit inits -> (
      match t with
      | Types.Array (elem, _) ->
          List.concat
            (List.mapi
               (fun i init ->
                 let offset = i * Types.size elem in
                 let pi, sub = offset_subplace place t offset elem in
                 pi @ emit_init sub elem init)
               inits)
      | Types.Structure tag ->
          let members = (Hashtbl.find Types.struct_table tag).Types.members in
          List.concat
            (List.map2
               (fun m init ->
                 let pi, sub =
                   offset_subplace place t m.Types.member_offset
                     m.Types.member_type
                 in
                 pi @ emit_init sub m.Types.member_type init)
               members inits)
      | _ -> failwith "Internal error: aggregate initializer on scalar")

and emit_tacky_for_if_statement condition then_clause = function
  | None ->
      let eval_cond, c = emit_tacky_for_exp condition in
      let end_label = Unique_ids.make_label "if_end" in
      eval_cond
      @ (T.JumpIfZero (c, end_label) :: emit_tacky_for_statement then_clause)
      @ [ T.Label end_label ]
  | Some else_clause ->
      let eval_cond, c = emit_tacky_for_exp condition in
      let end_label = Unique_ids.make_label "if_end" in
      let else_label = Unique_ids.make_label "else" in
      eval_cond
      @ (T.JumpIfZero (c, else_label) :: emit_tacky_for_statement then_clause)
      @ T.Jump end_label :: T.Label else_label
        :: emit_tacky_for_statement else_clause
      @ [ T.Label end_label ]

and emit_tacky_for_do_loop body condition id =
  let start_label = Unique_ids.make_label "do_loop_start" in
  let cont_label = continue_label id in
  let br_label = break_label id in
  let eval_condition, c = emit_tacky_for_exp condition in
  (T.Label start_label :: emit_tacky_for_statement body)
  @ (T.Label cont_label :: eval_condition)
  @ [ T.JumpIfNotZero (c, start_label); T.Label br_label ]

and emit_tacky_for_while_loop condition body id =
  let cont_label = continue_label id in
  let br_label = break_label id in
  let eval_condition, c = emit_tacky_for_exp condition in
  (T.Label cont_label :: eval_condition)
  @ (T.JumpIfZero (c, br_label) :: emit_tacky_for_statement body)
  @ [ T.Jump cont_label; T.Label br_label ]

and emit_tacky_for_for_loop init condition post body id =
  let start_label = Unique_ids.make_label "for_start" in
  let cont_label = continue_label id in
  let br_label = break_label id in
  let for_init_instructions =
    match init with
    | Ast.InitDecl d -> emit_var_declaration d
    | Ast.InitExp e -> begin
        match Option.map emit_tacky_for_exp e with
        | Some (instrs, _) -> instrs
        | None -> []
      end
  in
  let test_condition =
    match Option.map emit_tacky_for_exp condition with
    | Some (instrs, v) -> instrs @ [ T.JumpIfZero (v, br_label) ]
    | None -> []
  in
  let post_instructions =
    match Option.map emit_tacky_for_exp post with
    | Some (instrs, _) -> instrs
    | None -> []
  in
  for_init_instructions
  @ (T.Label start_label :: test_condition)
  @ emit_tacky_for_statement body
  @ (T.Label cont_label :: post_instructions)
  @ [ T.Jump start_label; T.Label br_label ]

and emit_tacky_for_switch condition body id cases default =
  let eval_cond, c = emit_tacky_for_exp condition in
  let ct = val_type c in
  let end_label = break_label id in
  (* linear dispatch: compare the condition against each case value,
     converted to the controlling expression's type *)
  let dispatch =
    List.concat_map
      (fun (value, label) ->
        let tmp = make_temp Types.Int in
        [
          T.Binary
            {
              op = T.Equal;
              src1 = c;
              src2 = T.Constant (Types.normalize ct value, ct);
              dst = tmp;
            };
          T.JumpIfNotZero (tmp, label);
        ])
      cases
  in
  let fallthrough =
    [ T.Jump (match default with Some l -> l | None -> end_label) ]
  in
  eval_cond @ dispatch @ fallthrough
  @ emit_tacky_for_statement body
  @ [ T.Label end_label ]

let emit_fun_declaration = function
  | Ast.FunDecl { name; params; body = Some (Block block_items); _ } ->
      let global = Symbols.is_global name in
      let ret_type =
        match (Symbols.get name).t with
        | Types.FunType { ret_type; _ } -> ret_type
        | _ -> failwith "Internal error: function has non-function type"
      in
      let body_instructions =
        List.concat_map emit_tacky_for_block_item block_items
      in
      let extra_return =
        if ret_type = Types.Void || Types.is_aggregate ret_type then
          [ T.Return None ]
        else [ T.Return (Some (T.Constant (0L, ret_type))) ]
      in
      Some
        (T.Function
           {
             name;
             global;
             params = List.map fst params;
             body = body_instructions @ extra_return;
           })
  | _ -> None

let convert_symbols_to_tacky all_symbols =
  let to_var (name, entry) =
    match entry.Symbols.attrs with
    | Symbols.StaticAttr { init; global } -> (
        let t = entry.Symbols.t in
        match init with
        | Symbols.Initial i ->
            Some (T.StaticVariable { name; global; t; init = [ Types.InitValue (i, t) ] })
        | Symbols.Tentative ->
            Some (T.StaticVariable { name; global; t; init = [ Types.InitZero (Types.size t) ] })
        | Symbols.AggregateInit lst ->
            Some (T.StaticVariable { name; global; t; init = lst })
        | Symbols.NoInitializer -> None)
    | _ -> None
  in
  List.filter_map to_var all_symbols

let tacky_gen (Ast.Program decls) =
  let tacky_fn_defs = List.filter_map emit_fun_declaration decls in
  let tacky_var_defs = convert_symbols_to_tacky (Symbols.bindings ()) in
  Tacky.Program (tacky_var_defs @ tacky_fn_defs)
