open Assembly

let param_passing_regs = Assembly.[ DI; SI; DX; CX; R8; R9 ]

let size_of_type (ctx : Context.t) t =
  match Types.size ctx.types t with
  | 1 -> Assembly.Byte
  | 2 -> Assembly.Word
  | 4 -> Assembly.Longword
  | 8 -> Assembly.Quadword
  | _ -> failwith "Internal error: bad object size"

let size_of_val (ctx : Context.t) v = size_of_type ctx (Tacky.type_of_val ctx.symbols v)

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

(* ---- Division by constants via magic numbers ----
   Generators follow the libdivide reference (Hacker's Delight); verified
   exhaustively at narrow widths and against random/edge dividends at 32/64. *)

let wrap_bits w v =
  if w = 64 then v else Int64.logand v (Int64.sub (Int64.shift_left 1L w) 1L)

let sign_extend_bits w v =
  if w = 64 then v else Int64.of_int32 (Int64.to_int32 v)

let is_pow2_bits v = v <> 0L && Int64.logand v (Int64.sub v 1L) = 0L

(* (multiplier, post-shift) for signed w-bit division by d; d is not 0, ±1
   or ±2^k. Codegen: q = mulhs(n, M); if d>0 && M<0 add n; if d<0 && M>0
   subtract n; q >>= s; q -= q >> (w-1). *)
let signed_magic w d =
  let open Int64 in
  let abs_d = abs d in
  let initial = shift_left 1L (w - 1) in
  let exponent = ref (w - 1) in
  let tmp = wrap_bits w (add initial (if d < 0L then 1L else 0L)) in
  let anc = wrap_bits w (sub (sub tmp 1L) (unsigned_rem tmp abs_d)) in
  let q1 = ref (unsigned_div initial anc) and r1 = ref (unsigned_rem initial anc) in
  let q2 = ref (unsigned_div initial abs_d) and r2 = ref (unsigned_rem initial abs_d) in
  let continue = ref true in
  while !continue do
    incr exponent;
    q1 := wrap_bits w (mul !q1 2L);
    r1 := wrap_bits w (mul !r1 2L);
    if unsigned_compare !r1 anc >= 0 then (
      q1 := wrap_bits w (add !q1 1L);
      r1 := sub !r1 anc);
    q2 := wrap_bits w (mul !q2 2L);
    r2 := wrap_bits w (mul !r2 2L);
    if unsigned_compare !r2 abs_d >= 0 then (
      q2 := wrap_bits w (add !q2 1L);
      r2 := sub !r2 abs_d);
    let delta = sub abs_d !r2 in
    continue := unsigned_compare !q1 delta < 0 || (!q1 = delta && !r1 = 0L)
  done;
  let m = add !q2 1L in
  let m = if d < 0L then neg m else m in
  (sign_extend_bits w m, !exponent - w)

(* (multiplier, pre-shift, post-shift, saturated-increment) for unsigned
   w-bit division by positive non-power-of-two d. *)
let rec unsigned_magic w num_bits d =
  let open Int64 in
  let extra_shift = w - num_bits in
  let initial = shift_left 1L (w - 1) in
  let q = ref (unsigned_div initial d) and r = ref (unsigned_rem initial d) in
  let ceil_log2_d =
    let rec go tmp acc =
      if tmp = 0L then acc else go (shift_right_logical tmp 1) (acc + 1)
    in
    go d 0
  in
  let down_m = ref 0L and down_e = ref 0 and has_down = ref false in
  let exponent = ref 0 in
  let rec loop () =
    if unsigned_compare !r (sub d !r) >= 0 then (
      q := wrap_bits w (add (mul !q 2L) 1L);
      r := wrap_bits w (sub (mul !r 2L) d))
    else (
      q := wrap_bits w (mul !q 2L);
      r := wrap_bits w (mul !r 2L));
    if
      !exponent + extra_shift >= ceil_log2_d
      || unsigned_compare (sub d !r) (shift_left 1L (!exponent + extra_shift)) <= 0
    then ()
    else begin
      if (not !has_down)
         && unsigned_compare !r (shift_left 1L (!exponent + extra_shift)) <= 0
      then (
        has_down := true;
        down_m := !q;
        down_e := !exponent);
      incr exponent;
      loop ()
    end
  in
  loop ();
  if !exponent < ceil_log2_d then (wrap_bits w (add !q 1L), 0, !exponent, false)
  else if logand d 1L = 1L then (!down_m, 0, !down_e, true)
  else
    let pre = ref 0 and sd = ref d in
    while logand !sd 1L = 0L do
      sd := shift_right_logical !sd 1;
      incr pre
    done;
    let m, _, post, _ = unsigned_magic w (num_bits - !pre) !sd in
    (m, !pre, post, false)

(* Magic constants are materialized once per function into a pseudoregister
   (kept in a register by allocation) rather than rematerialized per divide. *)
type magic_state = {
  consts : (operand_size * Int64.t, string) Hashtbl.t;
  loads : Assembly.instruction list ref;
}

let magic_const_pseudo (ctx : Context.t) magic size m =
  match Hashtbl.find_opt magic.consts (size, m) with
  | Some p -> p
  | None ->
      let t = if size = Assembly.Quadword then Types.Long else Types.Int in
      let p = Unique_ids.make_named_temporary ctx.ids "magic" in
      Symbols.add_automatic_var ctx.symbols p ~t;
      Hashtbl.replace magic.consts (size, m) p;
      magic.loads :=
        Assembly.Mov (size, Assembly.Imm m, Assembly.Pseudo p) :: !(magic.loads);
      p

(* Emit n/d or n%d for constant d using high-half multiplies instead of idiv.
   The quotient lands in DX; remainder is n - q*d. *)
let magic_divide (ctx : Context.t) ~magic ~signed size width n dst d op =
  let open Assembly in
  let finish q =
    if op = Tacky.Divide then q @ [ Mov (size, Reg DX, dst) ]
    else
      q
      @ [
          Mov (size, n, dst);
          Binary { op = Mult; size; src = Imm d; dst = Reg DX };
          Binary { op = Sub; size; src = Reg DX; dst };
        ]
  in
  if signed then
    let m, s = signed_magic width d in
    let addback =
      if d > 0L && m < 0L then
        [ Binary { op = Add; size; src = n; dst = Reg DX } ]
      else if d < 0L && m > 0L then
        [ Binary { op = Sub; size; src = n; dst = Reg DX } ]
      else []
    in
    let q =
      [ Mov (size, n, Reg AX); MulHigh (size, Pseudo (magic_const_pseudo ctx magic size m)) ]
      @ addback
      @ (if s > 0 then
           [ Binary { op = Sar; size; src = Imm (Int64.of_int s); dst = Reg DX } ]
         else [])
      @ [
          Mov (size, Reg DX, Reg R10);
          Binary
            { op = Sar; size; src = Imm (Int64.of_int (width - 1)); dst = Reg R10 };
          Binary { op = Sub; size; src = Reg R10; dst = Reg DX };
        ]
    in
    finish q
  else
    let m, pre, post, incr = unsigned_magic width width d in
    let pre_instrs, n1 =
      if pre > 0 then
        ( [
            Mov (size, n, Reg R10);
            Binary { op = Shr; size; src = Imm (Int64.of_int pre); dst = Reg R10 };
          ],
          Reg R10 )
      else ([], n)
    in
    let incr_instrs, n2 =
      if incr then
        ( [
            Mov (size, n1, Reg R11);
            Binary { op = Add; size; src = Imm 1L; dst = Reg R11 };
            (* A wrapped increment is below the original dividend. *)
            Cmp (size, n1, Reg R11);
            Mov (size, Imm 0L, Reg DX);
            SetCC (B, Reg DX);
            Binary { op = Sub; size; src = Reg DX; dst = Reg R11 };
          ],
          Reg R11 )
      else ([], n1)
    in
    let q =
      pre_instrs @ incr_instrs
      @ [ Mov (size, n2, Reg AX); UMulHigh (size, Pseudo (magic_const_pseudo ctx magic size m)) ]
      @
      if post > 0 then
        [ Binary { op = Shr; size; src = Imm (Int64.of_int post); dst = Reg DX } ]
      else []
    in
    finish q

(* ---- Struct calling convention (System V, integer eightbytes) ----
   A struct <= 16 bytes is passed/returned in 1-2 eightbyte registers; larger
   structs go on the stack and are returned via a hidden sret pointer. Struct
   bytes are reached with lea + offset since operands carry no displacement. *)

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
let assign_args (ctx : Context.t) arg_types =
  let reg = ref 0 and stack = ref 0 and stack_mode = ref false in
  let placements =
    List.map
      (fun t ->
        let size = Types.size ctx.types t in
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
      arg_types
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

let convert_function_call (ctx : Context.t) f args dst =
  let arg_types = List.map (Tacky.type_of_val ctx.symbols) args in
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
      when match (Symbols.get ctx.symbols name).t with
           | Types.FunType _ -> true
           | _ -> false ->
        (fun_ret_t (Symbols.get ctx.symbols name).t, Call name)
    | _ ->
        let ft =
          match Tacky.type_of_val ctx.symbols f with
          | Types.Pointer ft -> ft
          | _ -> failwith "Internal error: calling a non-function"
        in
        (fun_ret_t ft, CallIndirect (convert_val f))
  in
  let sret = Types.is_structure ret_t && Types.size ctx.types ret_t > 16 in
  let assign_types =
    if sret then Types.Pointer Types.Void :: arg_types else arg_types
  in
  let placements, stack_bytes = assign_args ctx assign_types in
  let padding = (16 - (stack_bytes mod 16)) mod 16 in
  let padding_instr = if padding = 0 then [] else [ AllocateStack padding ] in
  let arg_placements = if sret then List.tl placements else placements in
  let sret_instr =
    if sret then [ Lea (convert_val dst, Reg (reg_of_idx 0)) ] else []
  in
  let pass_reg arg = function
    | RegPlace (r, n) ->
        if Types.is_structure (Tacky.type_of_val ctx.symbols arg) then
          let size = Types.size ctx.types (Tacky.type_of_val ctx.symbols arg) in
          List.concat
            (List.init n (fun i ->
                 load_struct_eightbyte (convert_val arg) size i
                   (Reg (reg_of_idx (r + i)))))
        else [ Mov (size_of_val ctx arg, convert_val arg, Reg (reg_of_idx r)) ]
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
        if Types.is_structure (Tacky.type_of_val ctx.symbols arg) then
          let size = Types.size ctx.types (Tacky.type_of_val ctx.symbols arg) in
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
          | _ -> [ Mov (size_of_val ctx arg, a, Reg AX); Push (Reg AX) ])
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
    let size = Types.size ctx.types ret_t in
    let n = (size + 7) / 8 in
    instructions
    @ store_struct_eightbyte (Reg AX) (convert_val dst) size 0
    @ (if n = 2 then store_struct_eightbyte (Reg DX) (convert_val dst) size 1 else [])
  else if ret_t = Types.Void then instructions
  else instructions @ [ Mov (size_of_val ctx dst, Reg AX, convert_val dst) ]

let convert_instruction (ctx : Context.t) ~sret ~magic = function
  | Tacky.Copy { src; dst } ->
      Assembly.[ Mov (size_of_val ctx dst, convert_val src, convert_val dst) ]
  | Tacky.Return None -> (
      match sret with
      | Some sret_name -> [ Mov (Quadword, Pseudo sret_name, Reg AX); Ret ]
      | None -> [ Ret ])
  | Tacky.Return (Some tacky_val) ->
      let t = Tacky.type_of_val ctx.symbols tacky_val in
      if Types.is_structure t then
        let size = Types.size ctx.types t in
        if size > 16 then
          match sret with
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
      else [ Mov (size_of_val ctx tacky_val, convert_val tacky_val, Reg AX); Ret ]
  | Tacky.SignExtend { src; dst } ->
      Assembly.
        [
          SignExtend
            {
              src_size = size_of_val ctx src;
              dst_size = size_of_val ctx dst;
              src = convert_val src;
              dst = convert_val dst;
            };
        ]
  | Tacky.ZeroExtend { src; dst } ->
      Assembly.
        [
          ZeroExtend
            {
              src_size = size_of_val ctx src;
              dst_size = size_of_val ctx dst;
              src = convert_val src;
              dst = convert_val dst;
            };
        ]
  | Tacky.Truncate { src; dst } ->
      (* keeping the low bytes is just a narrow move *)
      Assembly.[ Mov (size_of_val ctx dst, convert_val src, convert_val dst) ]
  | Tacky.AddrOf { src; dst } ->
      (* Symbols defined in this translation unit use PC-relative addresses;
         external symbols go through the GOT so the object links as a PIE
         without text relocations. *)
      let dst = convert_val dst in
      (match Symbols.get_opt ctx.symbols src with
      | Some { attrs = Symbols.FunAttr _; _ } ->
          if Symbols.is_defined ctx.symbols src then Assembly.[ Lea (Data src, dst) ]
          else Assembly.[ Mov (Quadword, GotPCRel src, dst) ]
      | Some { attrs = Symbols.StaticAttr _; _ } ->
          if Symbols.is_defined ctx.symbols src then Assembly.[ Lea (Pseudo src, dst) ]
          else Assembly.[ Mov (Quadword, GotPCRel src, dst) ]
      | _ -> Assembly.[ Lea (Pseudo src, dst) ])
  | Tacky.Load { src; dst } ->
      Assembly.
        [
          Mov (Quadword, convert_val src, Reg R10);
          Mov (size_of_val ctx dst, Mem R10, convert_val dst);
        ]
  | Tacky.Store { src; dst } ->
      Assembly.
        [
          Mov (Quadword, convert_val dst, Reg R10);
          Mov (size_of_val ctx src, convert_val src, Mem R10);
        ]
  | Tacky.AddPtr { ptr; index; scale; dst } ->
      if scale = 1 || scale = 2 || scale = 4 || scale = 8 then
        (* x86 addressing modes scale by 1/2/4/8 for free *)
        Assembly.
          [ LeaIndexed (convert_val ptr, convert_val index, scale, convert_val dst) ]
      else
        let scale_instrs =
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
          Cmp (size_of_val ctx src, Imm 0L, asm_src);
          Mov (size_of_val ctx dst, Imm 0L, asm_dst);
          SetCC (E, asm_dst);
        ]
  | Tacky.Unary { op; src; dst } ->
      let asm_op = convert_unop op in
      let size = size_of_val ctx dst in
      Assembly.
        [ Mov (size, convert_val src, convert_val dst); Unary (asm_op, size, convert_val dst) ]
  | Tacky.Binary { op; src1; src2; dst } -> (
      let asm_src1 = convert_val src1 in
      let asm_src2 = convert_val src2 in
      let asm_dst = convert_val dst in
      match op with
      | Tacky.Equal | Tacky.NotEqual | Tacky.LessThan | Tacky.LessOrEqual
      | Tacky.GreaterThan | Tacky.GreaterOrEqual ->
          let cond_code = convert_cond_code op (Tacky.type_of_val ctx.symbols src1) in
          Assembly.
            [
              Cmp (size_of_val ctx src1, asm_src2, asm_src1);
              Mov (size_of_val ctx dst, Imm 0L, asm_dst);
              SetCC (cond_code, asm_dst);
            ]
      | Tacky.Divide | Tacky.Mod ->
          let size = size_of_val ctx src1 in
          let t = Tacky.type_of_val ctx.symbols src1 in
          let signed = Types.is_signed t in
          let width = 8 * Types.size ctx.types t in
          let magic_ok d =
            d <> 0L && d <> 1L && width >= 32
            &&
            if signed then
              d <> -1L && d <> Int64.min_int && not (is_pow2_bits d)
              && not (d < 0L && is_pow2_bits (Int64.neg d))
            else not (is_pow2_bits d)
          in
          (match src2 with
          | Tacky.Constant (d, _) when ctx.settings.opt_level >= 1 && magic_ok d ->
              magic_divide ctx ~magic ~signed size width asm_src1 asm_dst d op
          | _ ->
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
              @ Assembly.[ Mov (size, Reg result_reg, asm_dst) ])
      (* shl and shr only permit %cl or an immediate as the count operand *)
      | Tacky.ShiftLeft | Tacky.ShiftRight ->
          let size = size_of_val ctx dst in
          let shift_op =
            match (op, Types.is_signed (Tacky.type_of_val ctx.symbols src1)) with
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
                let width = 8 * Types.size ctx.types (Tacky.type_of_val ctx.symbols src1) in
                ([], Assembly.Imm (Int64.logand v (Int64.of_int (width - 1))))
            | _ ->
                ( [ Assembly.Mov (size_of_val ctx src2, asm_src2, Reg Assembly.CX) ],
                  Assembly.Reg Assembly.CX )
          in
          Assembly.(
            (Mov (size, asm_src1, asm_dst) :: prep_count)
            @ [ Binary { op = shift_op; size; src = count_operand; dst = asm_dst } ])
      | Tacky.Multiply ->
          let size = size_of_val ctx dst in
          (match (size_of_val ctx src1, src2) with
          | Assembly.Quadword, Tacky.Constant (c, _)
            when c = 3L || c = 5L || c = 9L ->
              (* x*3/5/9 = lea (x,x,2/4/8): one-cycle latency vs imul *)
              Assembly.
                [ LeaIndexed (asm_src1, asm_src1, Int64.to_int c - 1, asm_dst) ]
          | _ ->
              Assembly.
                [
                  Mov (size, asm_src1, asm_dst);
                  Binary { op = Mult; size; src = asm_src2; dst = asm_dst };
                ])
      | _ ->
          let asm_op = convert_binop op in
          let size = size_of_val ctx dst in
          Assembly.
            [
              Mov (size, asm_src1, asm_dst);
              Binary { op = asm_op; size; src = asm_src2; dst = asm_dst };
            ])
  | Tacky.Jump target -> Assembly.[ Jmp target ]
  | Tacky.JumpIfZero (cond, target) ->
      Assembly.
        [ Cmp (size_of_val ctx cond, Imm 0L, convert_val cond); JmpCC (E, target) ]
  | Tacky.JumpIfNotZero (cond, target) ->
      Assembly.
        [ Cmp (size_of_val ctx cond, Imm 0L, convert_val cond); JmpCC (NE, target) ]
  | Tacky.Label label -> Assembly.[ Label label ]
  | Tacky.FunCall { f; args; dst } -> convert_function_call ctx f args dst
  | Tacky.Phi _ -> failwith "Internal error: Phi must be lowered before codegen"

(* copy params to their pseudoregisters *)
let pass_params (ctx : Context.t) ~sret params =
  let param_types = List.map (fun p -> (Symbols.get ctx.symbols p).t) params in
  let assign_types =
    match sret with
    | Some _ -> Types.Pointer Types.Void :: param_types
    | None -> param_types
  in
  let placements, _ = assign_args ctx assign_types in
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
        if Types.is_structure (Symbols.get ctx.symbols param).t then
          let size = Types.size ctx.types (Symbols.get ctx.symbols param).t in
          List.concat
            (List.init n (fun i ->
                 store_struct_eightbyte (Reg (reg_of_idx (r + i))) (Pseudo param)
                   size i))
        else
          [ Mov (size_of_val ctx (Tacky.Var param), Reg (reg_of_idx r), Pseudo param) ]
    | StackPlace (off, _) ->
        if Types.is_structure (Symbols.get ctx.symbols param).t then
          let size = Types.size ctx.types (Symbols.get ctx.symbols param).t in
          [ Lea (Stack (16 + off), Reg R10); Lea (Pseudo param, Reg R11) ]
          @ copy_chunks size
        else
          [ Mov (size_of_val ctx (Tacky.Var param), Stack (16 + off), Pseudo param) ]
  in
  sret_instr @ List.concat (List.map2 pass_one params param_placements)

let convert_top_level (ctx : Context.t) = function
  | Tacky.Function { name; global; body; params } ->
      let ret_t =
        match (Symbols.get ctx.symbols name).t with
        | Types.FunType { ret_type; _ } -> ret_type
        | _ -> failwith "Internal error: function has non-function type"
      in
      let sret =
        if Types.is_structure ret_t && Types.size ctx.types ret_t > 16 then begin
          let sret_name = name ^ ".sret" in
          Symbols.add_automatic_var ctx.symbols sret_name ~t:(Types.Pointer ret_t);
          Some sret_name
        end
        else None
      in
      let magic = { consts = Hashtbl.create 8; loads = ref [] } in
      let instructions =
        pass_params ctx ~sret params
        @ List.concat_map (convert_instruction ctx ~sret ~magic) body
      in
      let instructions = List.rev !(magic.loads) @ instructions in
      Assembly.Function { name; global; instructions }
  | Tacky.StaticVariable { name; global; t; init } ->
      Assembly.StaticVariable { name; global; t; init }

let codegen (ctx : Context.t) (Tacky.Program top_levels) =
  Assembly.Program (List.map (convert_top_level ctx) top_levels)