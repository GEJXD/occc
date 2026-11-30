type reg = AX | CX | DX | DI | SI | R8 | R9 | R10 | R11 | BX | R12 | R13 | R14 | R15

(* Width of an operand or operation. SetCC always works on bytes; Push is
   always 8 bytes. *)
type operand_size = Byte | Word | Longword | Quadword

let size_bytes = function
  | Byte -> 1
  | Word -> 2
  | Longword -> 4
  | Quadword -> 8

(* Whether an immediate fits in a sign-extended 32-bit field (movq/addq/
   cmpq/pushq $imm). *)
let fits_signed32 v =
  Int64.(
    compare v (of_int32 Int32.min_int) >= 0
    && compare v (of_int32 Int32.max_int) <= 0)

type operand =
  | Imm of Int64.t
  | Reg of reg
  | Pseudo of string
  | Stack of int
  | Data of string
  | Mem of reg (* indirect: address held in a register *)
  | GotPCRel of string (* external symbol address loaded from the GOT *)

type unary_operator = Neg | Not

(* div and mod are same insruction in x64; Div is the unsigned variant *)
type binary_operator = Add | Sub | Mult | And | Or | Xor | Shl | Sar | Shr
type cond_code = E | NE | G | GE | L | LE | A | AE | B | BE

type instruction =
  | Mov of operand_size * operand * operand
  | Unary of unary_operator * operand_size * operand
  | Binary of {
      op : binary_operator;
      size : operand_size;
      src : operand;
      dst : operand;
    }
  | Cmp of operand_size * operand * operand
  | Jmp of string
  | JmpCC of cond_code * string
  | SetCC of cond_code * operand
  | Label of string
  | Idiv of operand_size * operand (* signed div; only takes one operand *)
  | Div of operand_size * operand (* unsigned div *)
  | Cdq of operand_size (* cdq / cqo: sign-extend AX into DX:AX *)
  | Test of operand_size * operand (* test op, op; flags for a zero check *)
  | MulHigh of operand_size * operand (* signed one-operand imul; high half in DX *)
  | UMulHigh of operand_size * operand (* unsigned one-operand mul; high half in DX *)
  (* conversions, lowered to Mov/Movsx/Movzx sequences by instruction fixup *)
  | SignExtend of {
      src_size : operand_size;
      dst_size : operand_size;
      src : operand;
      dst : operand;
    }
  | ZeroExtend of {
      src_size : operand_size;
      dst_size : operand_size;
      src : operand;
      dst : operand;
    }
  (* produced by fixup; src/dst are registers or memory, never immediates *)
  | Movsx of operand_size * operand_size * operand * operand
  | Movzx of operand_size * operand_size * operand * operand
  | Lea of operand * operand (* address computation; src is Stack/Data *)
  | LeaIndexed of operand * operand * int * operand (* dst = base + index*scale *)
  | AllocateStack of int (* subq %rsp *)
  | DeallocateStack of int (* addq %rsp *)
  | Push of operand
  | Call of string
  | CallIndirect of operand (* call *operand; target is a function pointer *)
  | Ret

type top_level =
  | Function of {
      name : string;
      global : bool;
      instructions : instruction list;
    }
  | StaticVariable of {
      name : string;
      global : bool;
      t : Types.t;
      init : Types.static_init list;
    }

type t = Program of top_level list

(* R10/R11 are reserved as scratch for instruction fixup, so they are not
   allocatable. BX and R12-R15 are callee-saved: usable, but a function that
   touches them must save/restore them. *)
let callee_saved_regs = [ BX; R12; R13; R14; R15 ]
let caller_saved_regs = [ AX; CX; DX; DI; SI; R8; R9; R10; R11 ]
let allocatable_regs = [ AX; CX; DX; DI; SI; R8; R9; BX; R12; R13; R14; R15 ]

let operands_of_instruction = function
  | Mov (_, a, b) -> [ a; b ]
  | Unary (_, _, a) -> [ a ]
  | Binary { src; dst; _ } -> [ src; dst ]
  | Cmp (_, a, b) -> [ a; b ]
  | SetCC (_, a) -> [ a ]
  | Idiv (_, a) | Div (_, a) -> [ a ]
  | Test (_, a) -> [ a ]
  | MulHigh (_, a) | UMulHigh (_, a) -> [ a ]
  | SignExtend { src; dst; _ } | ZeroExtend { src; dst; _ } -> [ src; dst ]
  | Movsx (_, _, a, b) | Movzx (_, _, a, b) | Lea (a, b) -> [ a; b ]
  | Push a -> [ a ]
  | LeaIndexed (a, b, _, c) -> [ a; b; c ]
  | CallIndirect a -> [ a ]
  | Jmp _ | JmpCC _ | Label _ | Cdq _ | AllocateStack _ | DeallocateStack _
  | Call _ | Ret ->
      []

(* Which callee-saved registers appear in a function body. *)
let used_callee_saved instructions =
  let mentions r =
    List.exists
      (fun instr ->
        List.exists
          (function Reg r' | Mem r' -> r' = r | _ -> false)
          (operands_of_instruction instr))
      instructions
  in
  List.filter mentions callee_saved_regs

(* Apply [f] to every operand of an instruction. *)
let map_operands f instr =
  match instr with
  | Mov (s, a, b) -> Mov (s, f a, f b)
  | Unary (op, s, a) -> Unary (op, s, f a)
  | Binary { op; size; src; dst } ->
      Binary { op; size; src = f src; dst = f dst }
  | Cmp (s, a, b) -> Cmp (s, f a, f b)
  | SetCC (cc, a) -> SetCC (cc, f a)
  | Idiv (s, a) -> Idiv (s, f a)
  | Div (s, a) -> Div (s, f a)
  | SignExtend r -> SignExtend { r with src = f r.src; dst = f r.dst }
  | ZeroExtend r -> ZeroExtend { r with src = f r.src; dst = f r.dst }
  | Movsx (ss, ds, a, b) -> Movsx (ss, ds, f a, f b)
  | Movzx (ss, ds, a, b) -> Movzx (ss, ds, f a, f b)
  | Test (s, a) -> Test (s, f a)
  | MulHigh (s, a) -> MulHigh (s, f a)
  | UMulHigh (s, a) -> UMulHigh (s, f a)
  | Lea (a, b) -> Lea (f a, f b)
  | Push a -> Push (f a)
  | LeaIndexed (a, b, s, c) -> LeaIndexed (f a, f b, s, f c)
  | CallIndirect a -> CallIndirect (f a)
  | (Jmp _ | JmpCC _ | Label _ | Cdq _ | AllocateStack _ | DeallocateStack _
    | Call _ | Ret) as i ->
      i
