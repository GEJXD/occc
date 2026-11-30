open Assembly

(* Whether an immediate is encodable for an instruction of this size.
   Narrow immediates may use the full unsigned range; quadword immediates
   are sign-extended from 32 bits. *)
let fits_imm size v =
  match size with
  | Byte -> Int64.(compare v (-128L) >= 0 && compare v 255L <= 0)
  | Word -> Int64.(compare v (-32768L) >= 0 && compare v 65535L <= 0)
  | Longword ->
      Int64.(
        compare v (of_int32 Int32.min_int) >= 0 && compare v 0xFFFFFFFFL <= 0)
  | Quadword -> fits_signed32 v

let normalize_imm size v =
  match size with
  | Byte -> Types.normalize Types.SChar v
  | Word -> Types.normalize Types.Short v
  | Longword -> Types.normalize Types.Int v
  | Quadword -> v

let is_mem = function Stack _ | Data _ -> true | _ -> false

let rec fixup_instruction instr =
  match instr with
  (* drop redundant register-to-self moves (often produced by allocation) *)
  | Mov (_, src, dst) when src = dst -> []
  (* a GOT load reads memory; a memory destination needs a scratch register *)
  | Mov (Quadword, GotPCRel name, dst) when is_mem dst ->
      [ Mov (Quadword, GotPCRel name, Reg R10); Mov (Quadword, Reg R10, dst) ]
  (* conversions: the extend instructions need a register destination and
     cannot take immediates; route through scratch as needed *)
  | SignExtend { src_size; dst_size; src; dst } ->
      let src_instrs, src' =
        match src with
        | Imm _ -> ([ Mov (src_size, src, Reg R10) ], Reg R10)
        | _ -> ([], src)
      in
      if is_mem dst then
        src_instrs
        @ [
            Movsx (src_size, dst_size, src', Reg R10);
            Mov (dst_size, Reg R10, dst);
          ]
      else src_instrs @ [ Movsx (src_size, dst_size, src', dst) ]
  | ZeroExtend { src_size; dst_size; src; dst } ->
      if src_size = Longword && dst_size = Quadword then
        (* a longword move into a register zero-extends to 64 bits; a memory
           destination needs the full quadword written *)
        if is_mem dst then
          [ Mov (Longword, src, Reg R10); Mov (Quadword, Reg R10, dst) ]
        else [ Mov (Longword, src, dst) ]
      else
        let src_instrs, src' =
          match src with
          | Imm _ -> ([ Mov (src_size, src, Reg R10) ], Reg R10)
          | _ -> ([], src)
        in
        if is_mem dst then
          src_instrs
          @ [
              Movzx (src_size, dst_size, src', Reg R10);
              Mov (dst_size, Reg R10, dst);
            ]
        else src_instrs @ [ Movzx (src_size, dst_size, src', dst) ]
  (* quadword immediates beyond signed 32 bits need movabs; a register
     destination takes it directly, otherwise route through a scratch that
     does not hold an indirect destination's address *)
  | Mov (Quadword, Imm i, Reg _) when not (fits_signed32 i) -> [ instr ]
  | Mov (Quadword, Imm i, dst) when not (fits_signed32 i) ->
      let scratch = if dst = Mem R10 then Reg R11 else Reg R10 in
      [ Mov (Quadword, Imm i, scratch); Mov (Quadword, scratch, dst) ]
  (* narrow moves keep only the low bytes of the immediate (truncation) *)
  | Mov (size, Imm i, dst) when not (fits_imm size i) ->
      [ Mov (size, Imm (normalize_imm size i), dst) ]
  (* MOV instructions can not have two memory operand in same time. *)
  | Mov (size, ((Stack _ | Data _) as src), ((Stack _ | Data _) as dst)) ->
      [ Mov (size, src, Reg R10); Mov (size, Reg R10, dst) ]
  (* indirect memory operands: x86 allows at most one memory operand, and
     the address register cannot be the destination of a load *)
  | Mov (size, Mem r, dst) when is_mem dst ->
      [ Mov (size, Mem r, Reg R11); Mov (size, Reg R11, dst) ]
  | Mov (size, src, Mem r) when is_mem src ->
      let scratch = if r = R11 then Reg R10 else Reg R11 in
      [ Mov (size, src, scratch); Mov (size, scratch, Mem r) ]
  | Lea (src, dst) when is_mem dst ->
      [ Lea (src, Reg R10); Mov (Quadword, Reg R10, dst) ]
  | Idiv (size, Imm i) -> [ Mov (size, Imm i, Reg R10); Idiv (size, Reg R10) ]
  | Div (size, Imm i) -> [ Mov (size, Imm i, Reg R10); Div (size, Reg R10) ]
  | MulHigh (size, Imm i) ->
      [ Mov (size, Imm i, Reg R10); MulHigh (size, Reg R10) ]
  | UMulHigh (size, Imm i) ->
      [ Mov (size, Imm i, Reg R10); UMulHigh (size, Reg R10) ]
  (* test needs a register or memory operand pair; only register tests are
     generated, but guard the memory forms anyway *)
  | Test (size, ((Stack _ | Data _ | Mem _) as op)) ->
      [ Cmp (size, Imm 0L, op) ]
  | LeaIndexed (base, index, scale, dst) ->
      let is_reg = function Reg _ -> true | _ -> false in
      let prep =
        match (base, index) with
        | Reg _, Reg _ -> ([], base, index)
        | Reg R11, _ ->
            ( [ Mov (Quadword, Reg R11, Reg R10); Mov (Quadword, index, Reg R11) ],
              Reg R10, Reg R11 )
        | Reg _, _ -> ([ Mov (Quadword, index, Reg R11) ], base, Reg R11)
        | _, Reg R10 ->
            ( [ Mov (Quadword, Reg R10, Reg R11); Mov (Quadword, base, Reg R10) ],
              Reg R10, Reg R11 )
        | _, Reg _ -> ([ Mov (Quadword, base, Reg R10) ], Reg R10, index)
        | _, _ ->
            ( [ Mov (Quadword, base, Reg R10); Mov (Quadword, index, Reg R11) ],
              Reg R10, Reg R11 )
      in
      let instrs, b, i = prep in
      if is_reg dst then instrs @ [ LeaIndexed (b, i, scale, dst) ]
      else
        instrs
        @ [ LeaIndexed (b, i, scale, Reg R10); Mov (Quadword, Reg R10, dst) ]
  (* quadword binary ops take sign-extended 32-bit immediates only *)
  | Binary ({ size = Quadword; src = Imm i; _ } as r) when not (fits_signed32 i) ->
      Mov (Quadword, Imm i, Reg R10)
      :: fixup_instruction (Binary { r with src = Reg R10 })
  | Binary { op = Mult; size; src; dst = (Stack _ | Data _) as dst } ->
      [
        Mov (size, dst, Reg R11);
        Binary { op = Mult; size; src; dst = Reg R11 };
        Mov (size, Reg R11, dst);
      ]
  | Binary
      {
        op = (Add | Sub | And | Or | Xor | Shl | Sar | Shr) as op;
        size;
        src = (Stack _ | Data _) as src;
        dst = (Stack _ | Data _) as dst;
      } ->
      [
        Mov (size, src, Reg R10);
        Binary { op; size; src = Reg R10; dst };
      ]
  | Cmp (size, Imm i, dst) when size = Quadword && not (fits_signed32 i) ->
      [ Mov (Quadword, Imm i, Reg R10); Cmp (size, Reg R10, dst) ]
  | Cmp (size, ((Stack _ | Data _) as src), ((Stack _ | Data _) as dst)) ->
      [ Mov (size, src, Reg R10); Cmp (size, Reg R10, dst) ]
  | Cmp (size, src, Imm i) ->
      (* x86 cmp takes an immediate only as its first operand; materialize
         a second-operand immediate, avoiding the register holding src *)
      let scratch =
        match src with Reg R11 | Mem R11 -> Reg R10 | _ -> Reg R11
      in
      [ Mov (size, Imm i, scratch); Cmp (size, src, scratch) ]
  | other -> [ other ]

let fixup_tl = function
  | Function { name; global; instructions } ->
      Function
        {
          name;
          global;
          instructions = List.concat_map fixup_instruction instructions;
        }
  | static_var -> static_var

let fixup_program (Program top_levels) =
  Program (List.map fixup_tl top_levels)

(* Frame layout runs after every instruction rewrite (including peephole): the
   callee-saved set that sizes and aligns the frame must match the set the
   emitter actually saves. Peephole can drop the last use of a callee-saved
   register, so computing the frame earlier could misalign rsp at call sites. *)
let layout_frame_tl (ctx : Context.t) = function
  | Function { name; global; instructions } ->
      let n_callee = List.length (used_callee_saved instructions) in
      (* The prologue saves callee-saved registers at rbp-8 .. rbp-8n. Local
         stack slots (negative offsets) must live BELOW that save area, so
         shift them down by 8n. Positive offsets are incoming stack arguments
         and stay put. *)
      let shift = 8 * n_callee in
      let shift_operand = function
        | Stack i when i < 0 -> Stack (i - shift)
        | other -> other
      in
      let shifted = List.map (map_operands shift_operand) instructions in
      let stack_bytes = -Symbols.get_bytes_required ctx.symbols name in
      let frame = Rounding.round_away_from_zero 16 stack_bytes in
      (* an odd number of callee-saved pushes misaligns rsp by 8; compensate
         so rsp stays 16-byte aligned at call sites *)
      let frame = if n_callee mod 2 = 1 then frame + 8 else frame in
      let prologue = if frame = 0 then [] else [ AllocateStack frame ] in
      Function { name; global; instructions = prologue @ shifted }
  | static_var -> static_var

let layout_frame_program (ctx : Context.t) (Program top_levels) =
  Program (List.map (layout_frame_tl ctx) top_levels)
