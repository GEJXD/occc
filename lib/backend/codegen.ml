open Assembly

let param_passing_regs = Assembly.[ DI; SI; DX; CX; R8; R9 ]

let size_of_type t =
  match Types.size t with
  | 1 -> Assembly.Byte
  | 2 -> Assembly.Word
  | 4 -> Assembly.Longword
  | 8 -> Assembly.Quadword
  | _ -> failwith "Internal error: bad object size"

let size_of_val v = size_of_type (Tacky.type_of_val v)

let convert_val = function
  | Tacky.Constant (v, _) -> Assembly.Imm v
  | Tacky.Var id -> Assembly.Pseudo id

let convert_unop = function
  | Tacky.Complement -> Assembly.Not
  | Tacky.Negate -> Assembly.Neg
  | Tacky.Not ->
      failwith "Internal error: can't convert TACKY not directly to assembly."

let convert_binop = function
  | Tacky.Add -> Assembly.Add
  | Tacky.Subtract -> Assembly.Sub
  | Tacky.Multiply -> Assembly.Mult
  | Tacky.BitXor -> Assembly.Xor
  | Tacky.BitOr -> Assembly.Or
  | Tacky.BitAnd -> Assembly.And
  | Tacky.ShiftLeft -> Assembly.Shl
  | Tacky.(
      ( ShiftRight | Divide | Mod | Equal | NotEqual | GreaterOrEqual
      | LessOrEqual | GreaterThan | LessThan )) ->
      failwith "Internal error: not a plain binary assembly instruction"

let convert_cond_code op t =
  let signed = Types.is_signed t in
  match op with
  | Tacky.Equal -> Assembly.E
  | Tacky.NotEqual -> Assembly.NE
  | Tacky.LessThan -> if signed then Assembly.L else Assembly.B
  | Tacky.LessOrEqual -> if signed then Assembly.LE else Assembly.BE
  | Tacky.GreaterThan -> if signed then Assembly.G else Assembly.A
  | Tacky.GreaterOrEqual -> if signed then Assembly.GE else Assembly.AE
  | _ -> failwith "Internal error: not a condition op"

(* ---- Struct calling convention (System V, integer eightbytes) ----
   A struct <= 16 bytes is passed/returned in 1-2 eightbyte registers; larger
   structs go on the stack and are returned via a hidden sret pointer. Struct
   bytes are reached with lea + offset since operands carry no displacement. *)
let current_sret = ref None

let reg_of_idx i = List.nth param_passing_regs i

let asm_size_of_bytes n =
  match n with
  | 1 -> Byte
  | 2 -> Word
  | 4 -> Longword
  | 8 -> Quadword
  | _ -> failwith "Internal error: bad chunk size"

let chunk_sizes size =
  let rec go n acc =
    if n >= 8 then go (n - 8) (8 :: acc)
    else if n >= 4 then go (n - 4) (4 :: acc)
    else if n >= 2 then go (n - 2) (2 :: acc)
    else if n >= 1 then go (n - 1) (1 :: acc)
    else List.rev acc
  in
  go size []

let eightbyte_size size i = min 8 (size - (8 * i))

type placement = RegPlace of int * int | StackPlace of int * int

(* Assign each arg/param to registers or a stack byte-offset. Structs consume
   ceil(size/8) registers (or stack slots); once anything goes to the stack,
   everything after it does too. Returns placements and total stack bytes. *)
let assign_args types =
  let reg = ref 0 and stack = ref 0 and stack_mode = ref false in
  let placements =
    List.map
      (fun t ->
        let size = Types.size t in
        let is_struct = Types.is_structure t in
        let nregs = if is_struct then (size + 7) / 8 else 1 in
        let mem_struct = is_struct && size > 16 in
        if !stack_mode || mem_struct || !reg + nregs > 6 then begin
          stack_mode := true;
          let nslots = if is_struct then (size + 7) / 8 else 1 in
          let off = !stack in
          stack := !stack + (nslots * 8);
          StackPlace (off, nslots)
        end
        else begin
          let r = !reg in
          reg := !reg + nregs;
          RegPlace (r, nregs)
        end)
      types
  in
  (placements, !stack)

let load_struct_eightbyte src size i dst =
  let n = eightbyte_size size i in
  [ Lea (src, Reg R10) ]
  @ (if i = 0 then []
     else [ Binary { op = Add; size = Quadword; src = Imm (Int64.of_int (8 * i)); dst = Reg R10 } ])
  @ [ Mov (asm_size_of_bytes n, Mem R10, dst) ]

let store_struct_eightbyte src dst size i =
  let n = eightbyte_size size i in
  [ Lea (dst, Reg R10) ]
  @ (if i = 0 then []
     else [ Binary { op = Add; size = Quadword; src = Imm (Int64.of_int (8 * i)); dst = Reg R10 } ])
  @ [ Mov (asm_size_of_bytes n, src, Mem R10) ]

(* Copy [size] bytes from the address in R10 to the address in R11. *)
let copy_chunks size =
  List.concat_map
    (fun n ->
      [
        Mov (asm_size_of_bytes n, Mem R10, Reg AX);
        Mov (asm_size_of_bytes n, Reg AX, Mem R11);
        Binary { op = Add; size = Quadword; src = Imm (Int64.of_int n); dst = Reg R10 };
        Binary { op = Add; size = Quadword; src = Imm (Int64.of_int n); dst = Reg R11 };
      ])
    (chunk_sizes size)

let convert_function_call f args dst =
  let arg_types = List.map Tacky.type_of_val args in
  (* A direct call targets a function symbol; an indirect call targets the
     value of a function pointer. *)
  let fun_ret_t ft =
    match ft with
    | Types.FunType { ret_type; _ } -> ret_type
    | _ -> failwith "Internal error: calling a non-function"
  in
  let ret_t, call_target =
    match f with
    | Tacky.Var name
      when match (Symbols.get name).t with
           | Types.FunType _ -> true
           | _ -> false ->
        (fun_ret_t (Symbols.get name).t, Call name)
    | _ ->
        let ft =
          match Tacky.type_of_val f with
          | Types.Pointer ft -> ft
          | _ -> failwith "Internal error: calling a non-function"
        in
        (fun_ret_t ft, CallIndirect (convert_val f))
  in
  let sret = Types.is_structure ret_t && Types.size ret_t > 16 in
  let assign_types =
    if sret then Types.Pointer Types.Void :: arg_types else arg_types
  in
  let placements, stack_bytes = assign_args assign_types in
  let padding = (16 - (stack_bytes mod 16)) mod 16 in
  let padding_instr = if padding = 0 then [] else [ AllocateStack padding ] in
  let arg_placements = if sret then List.tl placements else placements in
  let sret_instr =
    if sret then [ Lea (convert_val dst, Reg (reg_of_idx 0)) ] else []
  in
  let pass_reg arg = function
    | RegPlace (r, n) ->
        if Types.is_structure (Tacky.type_of_val arg) then
          let size = Types.size (Tacky.type_of_val arg) in
          List.concat
            (List.init n (fun i ->
                 load_struct_eightbyte (convert_val arg) size i
                   (Reg (reg_of_idx (r + i)))))
        else [ Mov (size_of_val arg, convert_val arg, Reg (reg_of_idx r)) ]
    | StackPlace _ -> []
  in
  let reg_instrs = List.concat (List.map2 pass_reg args arg_placements) in
  let stack_args =
    List.filter_map
      (fun (arg, p) -> match p with StackPlace _ -> Some (arg, p) | _ -> None)
      (List.combine args arg_placements)
  in
  let push_one (arg, p) =
    match p with
    | StackPlace (_, nslots) ->
        if Types.is_structure (Tacky.type_of_val arg) then
          let size = Types.size (Tacky.type_of_val arg) in
          let src = convert_val arg in
          List.concat
            (List.init nslots (fun j ->
                 let i = nslots - 1 - j in
                 let n = eightbyte_size size i in
                 [ Lea (src, Reg R10) ]
                 @ (if i = 0 then []
                    else [ Binary { op = Add; size = Quadword; src = Imm (Int64.of_int (8 * i)); dst = Reg R10 } ])
                 @ [ Mov (asm_size_of_bytes n, Mem R10, Reg R11); Push (Reg R11) ]))
        else
          let a = convert_val arg in
          (match a with
          | Imm v when fits_signed32 v -> [ Push a ]
          | Reg _ -> [ Push a ]
          | _ -> [ Mov (size_of_val arg, a, Reg AX); Push (Reg AX) ])
    | _ -> []
  in
  let stack_instrs = List.concat (List.rev_map push_one stack_args) in
  let call =
    padding_instr @ sret_instr @ reg_instrs @ stack_instrs @ [ call_target ]
  in
  let bytes_to_remove = stack_bytes + padding in
  let dealloc =
    if bytes_to_remove = 0 then [] else [ DeallocateStack bytes_to_remove ]
  in
  let instructions = call @ dealloc in
  if sret then instructions
  else if Types.is_structure ret_t then
    let size = Types.size ret_t in
    let n = (size + 7) / 8 in
    instructions
    @ store_struct_eightbyte (Reg AX) (convert_val dst) size 0
    @ (if n = 2 then store_struct_eightbyte (Reg DX) (convert_val dst) size 1 else [])
  else if ret_t = Types.Void then instructions
  else instructions @ [ Mov (size_of_val dst, Reg AX, convert_val dst) ]

let convert_instruction = function
  | Tacky.Copy { src; dst } ->
      Assembly.[ Mov (size_of_val dst, convert_val src, convert_val dst) ]
  | Tacky.Return None -> (
      match !current_sret with
      | Some sret_name -> [ Mov (Quadword, Pseudo sret_name, Reg AX); Ret ]
      | None -> [ Ret ])
  | Tacky.Return (Some tacky_val) ->
      let t = Tacky.type_of_val tacky_val in
      if Types.is_structure t then
        let size = Types.size t in
        if size > 16 then
          match !current_sret with
          | Some sret_name ->
              [ Mov (Quadword, Pseudo sret_name, Reg R11); Lea (convert_val tacky_val, Reg R10) ]
              @ copy_chunks size
              @ [ Mov (Quadword, Pseudo sret_name, Reg AX); Ret ]
          | None -> failwith "Internal error: large struct return without sret"
        else
          let n = (size + 7) / 8 in
          load_struct_eightbyte (convert_val tacky_val) size 0 (Reg AX)
          @ (if n = 2 then load_struct_eightbyte (convert_val tacky_val) size 1 (Reg DX) else [])
          @ [ Ret ]
      else [ Mov (size_of_val tacky_val, convert_val tacky_val, Reg AX); Ret ]
  | Tacky.SignExtend { src; dst } ->
      Assembly.
        [
          SignExtend
            {
              src_size = size_of_val src;
              dst_size = size_of_val dst;
              src = convert_val src;
              dst = convert_val dst;
            };
        ]
  | Tacky.ZeroExtend { src; dst } ->
      Assembly.
        [
          ZeroExtend
            {
              src_size = size_of_val src;
              dst_size = size_of_val dst;
              src = convert_val src;
              dst = convert_val dst;
            };
        ]
  | Tacky.Truncate { src; dst } ->
      (* keeping the low bytes is just a narrow move *)
      Assembly.[ Mov (size_of_val dst, convert_val src, convert_val dst) ]
  | Tacky.AddrOf { src; dst } ->
      (* the address of a function is its label; a variable's address is a
         stack/data slot resolved by replace_pseudos *)
      let src_op =
        match Symbols.get_opt src with
        | Some { attrs = Symbols.FunAttr _; _ } -> Data src
        | _ -> Pseudo src
      in
      Assembly.[ Lea (src_op, convert_val dst) ]
  | Tacky.Load { src; dst } ->
      Assembly.
        [
          Mov (Quadword, convert_val src, Reg R10);
          Mov (size_of_val dst, Mem R10, convert_val dst);
        ]
  | Tacky.Store { src; dst } ->
      Assembly.
        [
          Mov (Quadword, convert_val dst, Reg R10);
          Mov (size_of_val src, convert_val src, Mem R10);
        ]
  | Tacky.AddPtr { ptr; index; scale; dst } ->
      let scale_instrs =
        if scale = 1 then []
        else
          Assembly.
            [
              Binary
                {
                  op = Mult;
                  size = Quadword;
                  src = Imm (Int64.of_int scale);
                  dst = Reg R10;
                };
            ]
      in
      Assembly.
        (Mov (Quadword, convert_val ptr, convert_val dst)
         :: Mov (Quadword, convert_val index, Reg R10)
         :: scale_instrs)
      @ [ Binary { op = Add; size = Quadword; src = Reg R10; dst = convert_val dst } ]
  | Tacky.Unary { op = Not; src; dst } ->
      let asm_src = convert_val src in
      let asm_dst = convert_val dst in
      Assembly.
        [
          Cmp (size_of_val src, Imm 0L, asm_src);
          Mov (size_of_val dst, Imm 0L, asm_dst);
          SetCC (E, asm_dst);
        ]
  | Tacky.Unary { op; src; dst } ->
      let asm_op = convert_unop op in
      let size = size_of_val dst in
      Assembly.
        [ Mov (size, convert_val src, convert_val dst); Unary (asm_op, size, convert_val dst) ]
  | Tacky.Binary { op; src1; src2; dst } -> (
      let asm_src1 = convert_val src1 in
      let asm_src2 = convert_val src2 in
      let asm_dst = convert_val dst in
      match op with
      | Tacky.Equal | Tacky.NotEqual | Tacky.LessThan | Tacky.LessOrEqual
      | Tacky.GreaterThan | Tacky.GreaterOrEqual ->
          let cond_code = convert_cond_code op (Tacky.type_of_val src1) in
          Assembly.
            [
              Cmp (size_of_val src1, asm_src2, asm_src1);
              Mov (size_of_val dst, Imm 0L, asm_dst);
              SetCC (cond_code, asm_dst);
            ]
      | Tacky.Divide | Tacky.Mod ->
          let size = size_of_val src1 in
          let signed = Types.is_signed (Tacky.type_of_val src1) in
          let result_reg =
            if op = Tacky.Divide then Assembly.AX else Assembly.DX
          in
          let prep_dividend =
            if signed then Assembly.[ Mov (size, asm_src1, Reg AX); Cdq size ]
            else
              (* zero-extend the dividend into DX:AX *)
              Assembly.[ Mov (size, asm_src1, Reg AX); Mov (size, Imm 0L, Reg DX) ]
          in
          let div_instr =
            if signed then Assembly.Idiv (size, asm_src2)
            else Assembly.Div (size, asm_src2)
          in
          prep_dividend @ [ div_instr ]
          @ Assembly.[ Mov (size, Reg result_reg, asm_dst) ]
      (* shl and shr only permit %cl or an immediate as the count operand *)
      | Tacky.ShiftLeft | Tacky.ShiftRight ->
          let size = size_of_val dst in
          let shift_op =
            match (op, Types.is_signed (Tacky.type_of_val src1)) with
            | Tacky.ShiftLeft, _ -> Assembly.Shl
            | Tacky.ShiftRight, true -> Assembly.Sar
            | Tacky.ShiftRight, false -> Assembly.Shr
            | _ -> failwith "Internal error: not a shift"
          in
          let prep_count, count_operand =
            match asm_src2 with
            | Assembly.Imm v ->
                (* mask to the width, exactly as the hardware does; defined
                   counts are below the width and pass through unchanged *)
                let width = 8 * Types.size (Tacky.type_of_val src1) in
                ([], Assembly.Imm (Int64.logand v (Int64.of_int (width - 1))))
            | _ ->
                ( [ Assembly.Mov (size_of_val src2, asm_src2, Reg Assembly.CX) ],
                  Assembly.Reg Assembly.CX )
          in
          Assembly.(
            (Mov (size, asm_src1, asm_dst) :: prep_count)
            @ [ Binary { op = shift_op; size; src = count_operand; dst = asm_dst } ])
      | _ ->
          let asm_op = convert_binop op in
          let size = size_of_val dst in
          Assembly.
            [
              Mov (size, asm_src1, asm_dst);
              Binary { op = asm_op; size; src = asm_src2; dst = asm_dst };
            ])
  | Tacky.Jump target -> Assembly.[ Jmp target ]
  | Tacky.JumpIfZero (cond, target) ->
      Assembly.
        [ Cmp (size_of_val cond, Imm 0L, convert_val cond); JmpCC (E, target) ]
  | Tacky.JumpIfNotZero (cond, target) ->
      Assembly.
        [ Cmp (size_of_val cond, Imm 0L, convert_val cond); JmpCC (NE, target) ]
  | Tacky.Label label -> Assembly.[ Label label ]
  | Tacky.FunCall { f; args; dst } -> convert_function_call f args dst

(* copy params to their pseudoregisters *)
let pass_params ~sret params =
  let param_types = List.map (fun p -> (Symbols.get p).t) params in
  let assign_types =
    match sret with
    | Some _ -> Types.Pointer Types.Void :: param_types
    | None -> param_types
  in
  let placements, _ = assign_args assign_types in
  let param_placements =
    match sret with Some _ -> List.tl placements | None -> placements
  in
  let sret_instr =
    match sret with
    | Some sret_name -> [ Mov (Quadword, Reg (reg_of_idx 0), Pseudo sret_name) ]
    | None -> []
  in
  let pass_one param = function
    | RegPlace (r, n) ->
        if Types.is_structure (Symbols.get param).t then
          let size = Types.size (Symbols.get param).t in
          List.concat
            (List.init n (fun i ->
                 store_struct_eightbyte (Reg (reg_of_idx (r + i))) (Pseudo param)
                   size i))
        else
          [ Mov (size_of_val (Tacky.Var param), Reg (reg_of_idx r), Pseudo param) ]
    | StackPlace (off, _) ->
        if Types.is_structure (Symbols.get param).t then
          let size = Types.size (Symbols.get param).t in
          [ Lea (Stack (16 + off), Reg R10); Lea (Pseudo param, Reg R11) ]
          @ copy_chunks size
        else
          [ Mov (size_of_val (Tacky.Var param), Stack (16 + off), Pseudo param) ]
  in
  sret_instr @ List.concat (List.map2 pass_one params param_placements)

let convert_top_level = function
  | Tacky.Function { name; global; body; params } ->
      let ret_t =
        match (Symbols.get name).t with
        | Types.FunType { ret_type; _ } -> ret_type
        | _ -> failwith "Internal error: function has non-function type"
      in
      let sret =
        if Types.is_structure ret_t && Types.size ret_t > 16 then begin
          let sret_name = name ^ ".sret" in
          Symbols.add_automatic_var sret_name ~t:(Types.Pointer ret_t);
          current_sret := Some sret_name;
          Some sret_name
        end
        else begin
          current_sret := None;
          None
        end
      in
      let instructions =
        pass_params ~sret params @ List.concat_map convert_instruction body
      in
      Assembly.Function { name; global; instructions }
  | Tacky.StaticVariable { name; global; t; init } ->
      Assembly.StaticVariable { name; global; t; init }

let codegen (Tacky.Program top_levels) =
  Assembly.Program (List.map convert_top_level top_levels)
