(* Peephole optimizations on final assembly (after instruction fixup):
   - fuse compare / materialize / test / branch into compare + branch
   - forward lea'd stack/data addresses into the loads and stores that use them
   - drop jumps to the immediately following label
   - cmp $0, reg becomes test reg, reg *)

open Assembly

let invert_cc = function
  | E -> NE
  | NE -> E
  | G -> LE
  | LE -> G
  | L -> GE
  | GE -> L
  | A -> BE
  | BE -> A
  | B -> AE
  | AE -> B

let is_mem = function Stack _ | Data _ -> true | _ -> false

(* Whether an instruction reads the operand's value. SetCC is a partial
   write; treat it conservatively as a read so fusion never drops a value
   whose upper bytes survive. *)
let reads op instr =
  let mem_base = function Mem r -> op = Reg r | _ -> false in
  match instr with
  | Mov (_, src, _) -> src = op || mem_base src
  | Unary (_, _, dst) -> dst = op
  | Binary { src; dst; _ } -> src = op || dst = op || mem_base src
  | Cmp (_, a, b) -> a = op || b = op || mem_base a || mem_base b
  | Test (_, a) -> a = op || mem_base a
  | SetCC (_, a) -> a = op
  | Idiv (_, a) | Div (_, a) | MulHigh (_, a) | UMulHigh (_, a) ->
      a = op || op = Reg AX || mem_base a
  | Cdq _ -> op = Reg AX
  | SignExtend { src; _ } | ZeroExtend { src; _ } -> src = op || mem_base src
  | Movsx (_, _, a, _) | Movzx (_, _, a, _) -> a = op || mem_base a
  | Lea (src, _) -> src = op || mem_base src
  | LeaIndexed (b, i, _, _) -> b = op || i = op
  | Push a -> a = op || mem_base a
  | CallIndirect a -> a = op || mem_base a
  | _ -> false

(* Whether an instruction fully overwrites the operand. *)
let writes op instr =
  match instr with
  | Mov (size, _, dst) ->
      (* narrow moves leave the upper bytes of the destination intact *)
      dst = op
      &&
      (match dst with
      | Reg _ -> size = Longword || size = Quadword
      | _ -> size = Quadword)
  | SignExtend { dst; _ } | ZeroExtend { dst; _ } -> dst = op
  | Movsx (_, _, _, b) | Movzx (_, _, _, b) -> b = op
  | Lea (_, dst) -> dst = op
  | LeaIndexed (_, _, _, dst) -> dst = op
  | Idiv _ | Div _ | MulHigh _ | UMulHigh _ -> op = Reg AX || op = Reg DX
  | Cdq _ -> op = Reg DX
  | _ -> false

(* [op] is dead after index [i] if no instruction reads it before a full
   overwrite. Only straight-line code is analyzed: any label or jump makes
   the answer conservative. A call kills caller-saved registers. *)
let rec dead_after arr n i op =
  if i >= n then true
  else
    match arr.(i) with
    | Ret -> true
    | Call _ -> (
        match op with
        | Reg r when List.mem r caller_saved_regs -> true
        | _ -> dead_after arr n (i + 1) op)
    | Jmp _ | JmpCC _ | Label _ -> false
    | instr ->
        if reads op instr then false
        else if writes op instr then true
        else dead_after arr n (i + 1) op

(* Try to rewrite the window starting at [i]; returns replacement
   instructions and how many original instructions they consume. *)
let rec window arr n i =
  let default () = ([ arr.(i) ], 1) in
  (* compare -> materialize -> setcc -> test -> branch *)
  let fused cc1 cc2 s b a l t =
    if dead_after arr n (i + 5) t then
      let cc = if cc2 = E then invert_cc cc1 else cc1 in
      Some ([ Cmp (s, b, a); JmpCC (cc, l) ], 5)
    else None
  in
  if i + 4 < n then
    match (arr.(i), arr.(i + 1), arr.(i + 2), arr.(i + 3), arr.(i + 4)) with
    | Cmp (s, b, a), Mov (_, Imm 0L, t), SetCC (cc1, t1), Cmp (_, Imm 0L, t2), JmpCC (cc2, l)
      when t1 = t && t2 = t -> (
        match fused cc1 cc2 s b a l t with Some r -> r | None -> default ())
    | _ -> (
        match address_forward arr n i with
        | Some r -> r
        | None -> jump_next arr n i)
  else
    match address_forward arr n i with
    | Some r -> r
    | None -> jump_next arr n i

(* lea addr, r ; mov r, %r10 ; mov (r10), x  ->  mov addr, x  (and stores) *)
and address_forward arr n i =
  match arr.(i) with
  | Lea (addr, Reg r) when is_mem addr ->
      let load dst size =
        if is_mem dst then
          [ Mov (size, addr, Reg R11); Mov (size, Reg R11, dst) ]
        else [ Mov (size, addr, dst) ]
      in
      let store src size =
        if is_mem src then
          [ Mov (size, src, Reg R11); Mov (size, Reg R11, addr) ]
        else [ Mov (size, src, addr) ]
      in
      if i + 2 < n then
        match (arr.(i + 1), arr.(i + 2)) with
        | Mov (Quadword, Reg r', Reg R10), Mov (size, Mem R10, dst)
          when r' = r && dead_after arr n (i + 3) (Reg r) ->
            Some (load dst size, 3)
        | Mov (Quadword, Reg r', Reg R10), Mov (size, src, Mem R10)
          when r' = r && dead_after arr n (i + 3) (Reg r) ->
            Some (store src size, 3)
        | Mov (size, Mem R10, dst), _ when r = R10 && dead_after arr n (i + 2) (Reg R10) ->
            Some (load dst size, 2)
        | Mov (size, src, Mem R10), _ when r = R10 && dead_after arr n (i + 2) (Reg R10) ->
            Some (store src size, 2)
        | _ -> None
      else if i + 1 < n then
        match arr.(i + 1) with
        | Mov (size, Mem R10, dst) when r = R10 && dead_after arr n (i + 2) (Reg R10) ->
            Some (load dst size, 2)
        | Mov (size, src, Mem R10) when r = R10 && dead_after arr n (i + 2) (Reg R10) ->
            Some (store src size, 2)
        | _ -> None
      else None
  | _ -> None

and jump_next arr n i =
  if i + 1 < n then
    match (arr.(i), arr.(i + 1)) with
    | Jmp l, Label l' when l = l' -> ([], 1)
    | JmpCC (_, l), Label l' when l = l' -> ([], 1)
    | _ -> ([ arr.(i) ], 1)
  else ([ arr.(i) ], 1)

let optimize_function instructions =
  let arr = Array.of_list instructions in
  let n = Array.length arr in
  let out = ref [] in
  let i = ref 0 in
  while !i < n do
    let repl, skip = window arr n !i in
    out := List.rev_append repl !out;
    i := !i + skip
  done;
  List.rev !out
  |> List.map (function
       | Cmp (size, Imm 0L, Reg r) -> Test (size, Reg r)
       | instr -> instr)

let optimize_program (Program top_levels) =
  Program
    (List.map
       (function
         | Function f ->
             Function { f with instructions = optimize_function f.instructions }
         | StaticVariable _ as sv -> sv)
       top_levels)
