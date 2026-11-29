open Assembly

let fixup_instruction = function
  (* drop redundant register-to-self moves (often produced by allocation) *)
  | Mov (src, dst) when src = dst -> []
  (* MOV instructions can not have two memory operand in same time. *)
  | Mov (((Stack _ | Data _) as src), ((Stack _ | Data _) as dst)) ->
      [ Mov (src, Reg R10); Mov (Reg R10, dst) ]
  | Idiv (Imm i) -> [ Mov (Imm i, Reg R10); Idiv (Reg R10) ]
  | Binary
      {
        op = (Add | Sub | And | Or | Xor | Shl | Sar) as op;
        src = (Stack _ | Data _) as src;
        dst = (Stack _ | Data _) as dst;
      } ->
      [ Mov (src, Reg R10); Binary { op; src = Reg R10; dst } ]
  | Binary { op = Mult; src; dst = (Stack _ | Data _) as dst } ->
      [
        Mov (dst, Reg R11);
        Binary { op = Mult; src; dst = Reg R11 };
        Mov (Reg R11, dst);
      ]
  | Cmp (((Stack _ | Data _) as src), ((Stack _ | Data _) as dst)) ->
      [ Mov (src, Reg R10); Cmp (Reg R10, dst) ]
  | Cmp (src, Imm i) -> [ Mov (Imm i, Reg R11); Cmp (src, Reg R11) ]
  | other -> [ other ]

let fixup_tl = function
  | Function { name; global; instructions } ->
      let fixed = List.concat_map fixup_instruction instructions in
      let n_callee = List.length (used_callee_saved fixed) in
      (* The prologue saves callee-saved registers at rbp-8 .. rbp-8n. Local
         stack slots (negative offsets) must live BELOW that save area, so
         shift them down by 8n to avoid overlapping the saved registers.
         Positive offsets are incoming stack arguments and stay put. *)
      let shift = 8 * n_callee in
      let shift_operand = function
        | Stack i when i < 0 -> Stack (i - shift)
        | other -> other
      in
      let shifted = List.map (map_operands shift_operand) fixed in
      let stack_bytes = -Symbols.get_bytes_required name in
      let frame = Rounding.round_away_from_zero 16 stack_bytes in
      (* an odd number of callee-saved pushes misaligns rsp by 8; compensate
         so rsp stays 16-byte aligned at call sites *)
      let frame = if n_callee mod 2 = 1 then frame + 8 else frame in
      Function
        { name; global; instructions = AllocateStack frame :: shifted }
  | static_var -> static_var

let fixup_program (Program top_levels) =
  let fixed_functions = List.map fixup_tl top_levels in
  Program fixed_functions