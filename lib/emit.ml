open Assembly

let align_directive () =
  match !Settings.platform with OS_X -> ".balign" | Linux -> ".align"

let show_reg size =
  match size with
  | Byte -> (
      function
      | AX -> "%al"
      | CX -> "%cl"
      | DX -> "%dl"
      | DI -> "%dil"
      | SI -> "%sil"
      | R8 -> "%r8b"
      | R9 -> "%r9b"
      | R10 -> "%r10b"
      | R11 -> "%r11b"
      | BX -> "%bl"
      | R12 -> "%r12b"
      | R13 -> "%r13b"
      | R14 -> "%r14b"
      | R15 -> "%r15b")
  | Word -> (
      function
      | AX -> "%ax"
      | CX -> "%cx"
      | DX -> "%dx"
      | DI -> "%di"
      | SI -> "%si"
      | R8 -> "%r8w"
      | R9 -> "%r9w"
      | R10 -> "%r10w"
      | R11 -> "%r11w"
      | BX -> "%bx"
      | R12 -> "%r12w"
      | R13 -> "%r13w"
      | R14 -> "%r14w"
      | R15 -> "%r15w")
  | Longword -> (
      function
      | AX -> "%eax"
      | CX -> "%ecx"
      | DX -> "%edx"
      | DI -> "%edi"
      | SI -> "%esi"
      | R8 -> "%r8d"
      | R9 -> "%r9d"
      | R10 -> "%r10d"
      | R11 -> "%r11d"
      | BX -> "%ebx"
      | R12 -> "%r12d"
      | R13 -> "%r13d"
      | R14 -> "%r14d"
      | R15 -> "%r15d")
  | Quadword -> (
      function
      | AX -> "%rax"
      | CX -> "%rcx"
      | DX -> "%rdx"
      | DI -> "%rdi"
      | SI -> "%rsi"
      | R8 -> "%r8"
      | R9 -> "%r9"
      | R10 -> "%r10"
      | R11 -> "%r11"
      | BX -> "%rbx"
      | R12 -> "%r12"
      | R13 -> "%r13"
      | R14 -> "%r14"
      | R15 -> "%r15")

let show_label label =
  match !Settings.platform with OS_X -> "_" ^ label | Linux -> label

let show_local_label label =
  match !Settings.platform with OS_X -> "L" ^ label | Linux -> ".L" ^ label

let show_fn_name (ctx : Context.t) f =
  match !Settings.platform with
  | OS_X -> "_" ^ f
  | Linux -> if Symbols.is_defined ctx.symbols f then f else f ^ "@PLT"

let show_operand size = function
  | Reg reg -> show_reg size reg
  | Stack i -> Printf.sprintf "%d(%%rbp)" i
  | Imm i -> Printf.sprintf "$%Ld" i
  (* print pseudoregister is only for debugging *)
  | Pseudo name -> Printf.sprintf "%%%s" name
  | Data name -> Printf.sprintf "%s(%%rip)" (show_label name)
  | Mem reg -> Printf.sprintf "(%s)" (show_reg Quadword reg)
  | GotPCRel name -> Printf.sprintf "%s@GOTPCREL(%%rip)" (show_label name)

let show_byte_operand = function
  | Reg reg -> show_reg Byte reg
  | other -> show_operand Byte other

let show_quadword_operand = function
  | Reg reg -> show_reg Quadword reg
  | other -> show_operand Quadword other

let size_suffix = function
  | Byte -> "b"
  | Word -> "w"
  | Longword -> "l"
  | Quadword -> "q"

let show_unary_instruction op size =
  (match op with Neg -> "neg" | Not -> "not") ^ size_suffix size

let show_binary_instruction op size =
  (match op with
   | Add -> "add"
   | Sub -> "sub"
   | Mult -> "imul"
   | And -> "and"
   | Or -> "or"
   | Xor -> "xor"
   | Shl -> "shl"
   | Sar -> "sar"
   | Shr -> "shr")
  ^ size_suffix size

let show_cond_code = function
  | E -> "e"
  | NE -> "ne"
  | G -> "g"
  | GE -> "ge"
  | L -> "l"
  | LE -> "le"
  | A -> "a"
  | AE -> "ae"
  | B -> "b"
  | BE -> "be"

let show_movsx ss ds =
  match (ss, ds) with
  | Byte, Longword -> "movsbl"
  | Byte, Quadword -> "movsbq"
  | Word, Longword -> "movswl"
  | Word, Quadword -> "movswq"
  | Longword, Quadword -> "movslq"
  | _ -> failwith "Internal error: bad sign-extend widths"

let show_movzx ss ds =
  match (ss, ds) with
  | Byte, Longword -> "movzbl"
  | Byte, Quadword -> "movzbq"
  | Word, Longword -> "movzwl"
  | Word, Quadword -> "movzwq"
  | _ -> failwith "Internal error: bad zero-extend widths"

(* [used] is the list of callee-saved registers this function touches; the
   epilogue must restore them before returning. *)
let emit_instruction ctx chan used = function
  | Mov (Quadword, Imm i, Reg reg) when not (fits_signed32 i) ->
      (* 64-bit immediates beyond signed 32 bits need movabs *)
      Printf.fprintf chan "\tmovabsq $%Ld, %s\n" i (show_reg Quadword reg)
  | Mov (size, src, dst) ->
      Printf.fprintf chan "\tmov%s %s, %s\n" (size_suffix size)
        (show_operand size src) (show_operand size dst)
  | Lea (src, dst) ->
      Printf.fprintf chan "\tleaq %s, %s\n"
        (show_operand Quadword src) (show_operand Quadword dst)
  | LeaIndexed (base, index, scale, dst) ->
      Printf.fprintf chan "\tleaq (%s,%s,%d), %s\n"
        (show_operand Quadword base) (show_operand Quadword index)
        scale (show_operand Quadword dst)
  | Unary (op, size, dst) ->
      Printf.fprintf chan "\t%s %s\n"
        (show_unary_instruction op size)
        (show_operand size dst)
  | Binary { op = Mult; size; src = (Imm _ as src); dst } ->
      (* three-operand imul: imull $imm, dst, dst *)
      Printf.fprintf chan "\t%s %s, %s, %s\n"
        (show_binary_instruction Mult size)
        (show_operand size src) (show_operand size dst) (show_operand size dst)
  | Binary { op; size; src; dst } ->
      let src_repr =
        match (op, src) with
        | (Shl | Sar | Shr), Reg CX -> "%cl"
        | _ -> show_operand size src
      in
      Printf.fprintf chan "\t%s %s, %s\n"
        (show_binary_instruction op size)
        src_repr (show_operand size dst)
  | Cmp (size, src, dst) ->
      Printf.fprintf chan "\tcmp%s %s, %s\n" (size_suffix size)
        (show_operand size src) (show_operand size dst)
  | Idiv (size, operand) ->
      Printf.fprintf chan "\tidiv%s %s\n" (size_suffix size)
        (show_operand size operand)
  | Div (size, operand) ->
      Printf.fprintf chan "\tdiv%s %s\n" (size_suffix size)
        (show_operand size operand)
  | Cdq Longword -> Printf.fprintf chan "\tcdq\n"
  | Cdq Quadword -> Printf.fprintf chan "\tcqo\n"
  | Cdq (Byte | Word) -> failwith "Internal error: narrow dividend"
  | Test (size, operand) ->
      Printf.fprintf chan "\ttest%s %s, %s\n" (size_suffix size)
        (show_operand size operand) (show_operand size operand)
  | MulHigh (size, operand) ->
      Printf.fprintf chan "\timul%s %s\n" (size_suffix size)
        (show_operand size operand)
  | UMulHigh (size, operand) ->
      Printf.fprintf chan "\tmul%s %s\n" (size_suffix size)
        (show_operand size operand)
  | SignExtend { src_size; dst_size; src; dst } ->
      (* only reached by the pre-fixup debug dump; fixup lowers these *)
      Printf.fprintf chan "\t%s %s, %s\n"
        (show_movsx src_size dst_size)
        (show_operand src_size src) (show_operand dst_size dst)
  | ZeroExtend { src_size; dst_size; src; dst } ->
      Printf.fprintf chan "\t%s %s, %s\n"
        (show_movzx src_size dst_size)
        (show_operand src_size src) (show_operand dst_size dst)
  | Movsx (ss, ds, src, dst) ->
      Printf.fprintf chan "\t%s %s, %s\n" (show_movsx ss ds)
        (show_operand ss src) (show_operand ds dst)
  | Movzx (ss, ds, src, dst) ->
      Printf.fprintf chan "\t%s %s, %s\n" (show_movzx ss ds)
        (show_operand ss src) (show_operand ds dst)
  | Jmp label -> Printf.fprintf chan "\tjmp %s\n" (show_local_label label)
  | JmpCC (code, label) ->
      Printf.fprintf chan "\tj%s %s\n" (show_cond_code code)
        (show_local_label label)
  | SetCC (code, operand) ->
      Printf.fprintf chan "\tset%s %s\n" (show_cond_code code)
        (show_byte_operand operand)
  | Label label -> Printf.fprintf chan "%s:\n" (show_local_label label)
  | AllocateStack i -> Printf.fprintf chan "\tsubq $%d, %%rsp\n\n" i
  | DeallocateStack i -> Printf.fprintf chan "\taddq $%d, %%rsp\n\n" i
  | Push op -> Printf.fprintf chan "\tpushq %s\n" (show_quadword_operand op)
  | Call f -> Printf.fprintf chan "\tcall %s\n" (show_fn_name ctx f)
  | CallIndirect op ->
      Printf.fprintf chan "\tcall *%s\n" (show_quadword_operand op)
  | Ret ->
      if used = [] then
        Printf.fprintf chan "\tmovq %%rbp, %%rsp\n\tpopq %%rbp\n\tret\n"
      else begin
        (* point rsp at the saved callee-saved registers, pop them in reverse
           push order, then restore rbp and return *)
        Printf.fprintf chan "\tleaq -%d(%%rbp), %%rsp\n"
          (8 * List.length used);
        List.iter
          (fun r -> Printf.fprintf chan "\tpopq %s\n" (show_reg Quadword r))
          (List.rev used);
        Printf.fprintf chan "\tpopq %%rbp\n\tret\n"
      end

let emit_global_directive chan global label =
  if global then Printf.fprintf chan "\t.globl %s\n" label else ()

let emit_top_level (ctx : Context.t) chan = function
  | Function { name; global; instructions } ->
      let label = show_label name in
      let used = used_callee_saved instructions in
      emit_global_directive chan global label;
      Printf.fprintf chan "\n\t.text\n%s:\n\tpushq %%rbp\n\tmovq %%rsp, %%rbp\n"
        label;
      List.iter
        (fun r -> Printf.fprintf chan "\tpushq %s\n" (show_reg Quadword r))
        used;
      List.iter (emit_instruction ctx chan used) instructions
  | StaticVariable { name; global; t; init } ->
      let label = show_label name in
      let size = Types.size ctx.types t in
      let align = Types.alignment ctx.types t in
      emit_global_directive chan global label;
      let all_zero =
        List.for_all (function Types.InitZero _ -> true | _ -> false) init
      in
      if all_zero then
        Printf.fprintf chan "\n\t.bss\n\t%s %d\n%s:\n\t.zero %d\n"
          (align_directive ()) align label size
      else begin
        Printf.fprintf chan "\n\t.data\n\t%s %d\n%s:\n"
          (align_directive ()) align label;
        List.iter
          (fun piece ->
            match piece with
            | Types.InitValue (v, vt) ->
                let directive =
                  match Types.size ctx.types vt with
                  | 1 -> ".byte"
                  | 2 -> ".short"
                  | 4 -> ".long"
                  | _ -> ".quad"
                in
                Printf.fprintf chan "\t%s %Ld\n" directive v
            | Types.InitZero n -> Printf.fprintf chan "\t.zero %d\n" n
            | Types.InitAddr (s, off, width) ->
                let directive =
                  match width with
                  | 1 -> ".byte"
                  | 2 -> ".short"
                  | 4 -> ".long"
                  | _ -> ".quad"
                in
                let addr =
                  if off = 0 then show_label s
                  else Printf.sprintf "%s%+d" (show_label s) off
                in
                Printf.fprintf chan "\t%s %s\n" directive addr)
          init
      end

let emit_stack_note chan =
  match !Settings.platform with
  | OS_X -> ()
  | Linux -> Printf.fprintf chan "\t.section .note.GNU-stack,\"\",@progbits\n"

let emit (ctx : Context.t) assembly_file (Program top_levels) =
  let output_channel = open_out assembly_file in
  List.iter (emit_top_level ctx output_channel) top_levels;
  emit_stack_note output_channel;
  close_out output_channel
