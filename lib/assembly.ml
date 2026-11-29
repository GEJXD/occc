type reg = AX | CX | DX | DI | SI | R8 | R9 | R10 | R11 | BX | R12 | R13 | R14 | R15

type operand =
  | Imm of int
  | Reg of reg
  | Pseudo of string
  | Stack of int
  | Data of string

type unary_operator = Neg | Not

(* div and mod are same insruction in x64 *)
type binary_operator = Add | Sub | Mult | And | Or | Xor | Shl | Sar
type cond_code = E | NE | G | GE | L | LE

type instruction =
  | Mov of operand * operand
  | Unary of unary_operator * operand
  | Binary of { op : binary_operator; src : operand; dst : operand }
  | Cmp of operand * operand
  | Jmp of string
  | JmpCC of cond_code * string
  | SetCC of cond_code * operand
  | Label of string
  | Idiv of operand (* div instruction only take one operand *)
  | Cdq (* sign extends %eax to %edx *)
  | AllocateStack of int (* subq %rsp *)
  | DeallocateStack of int (* addq %rsp *)
  | Push of operand
  | Call of string
  | Ret

type top_level =
  | Function of {
      name : string;
      global : bool;
      instructions : instruction list;
    }
  | StaticVariable of { name : string; global : bool; init : int }

type t = Program of top_level list

(* R10/R11 are reserved as scratch for instruction fixup, so they are not
   allocatable. BX and R12-R15 are callee-saved: usable, but a function that
   touches them must save/restore them. *)
let callee_saved_regs = [ BX; R12; R13; R14; R15 ]
let caller_saved_regs = [ AX; CX; DX; DI; SI; R8; R9; R10; R11 ]
let allocatable_regs = [ AX; CX; DX; DI; SI; R8; R9; BX; R12; R13; R14; R15 ]

let operands_of_instruction = function
  | Mov (a, b) -> [ a; b ]
  | Unary (_, a) -> [ a ]
  | Binary { src; dst; _ } -> [ src; dst ]
  | Cmp (a, b) -> [ a; b ]
  | SetCC (_, a) -> [ a ]
  | Idiv a -> [ a ]
  | Push a -> [ a ]
  | Jmp _ | JmpCC _ | Label _ | Cdq | AllocateStack _ | DeallocateStack _
  | Call _ | Ret ->
      []

(* Which callee-saved registers appear in a function body. *)
let used_callee_saved instructions =
  let mentions r =
    List.exists
      (fun instr ->
        List.exists
          (function Reg r' -> r' = r | _ -> false)
          (operands_of_instruction instr))
      instructions
  in
  List.filter mentions callee_saved_regs

(* Apply [f] to every operand of an instruction. *)
let map_operands f instr =
  match instr with
  | Mov (a, b) -> Mov (f a, f b)
  | Unary (op, a) -> Unary (op, f a)
  | Binary { op; src; dst } -> Binary { op; src = f src; dst = f dst }
  | Cmp (a, b) -> Cmp (f a, f b)
  | SetCC (cc, a) -> SetCC (cc, f a)
  | Idiv a -> Idiv (f a)
  | Push a -> Push (f a)
  | (Jmp _ | JmpCC _ | Label _ | Cdq | AllocateStack _ | DeallocateStack _
    | Call _ | Ret) as i ->
      i
