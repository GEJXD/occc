(** Control-flow analysis over a TACKY function body.

    Builds a basic-block CFG, then computes:
    - the dominator tree (Cooper–Harvey–Kennedy iterative algorithm),
    - back edges (n -> h where h dominates n),
    - natural loops (header + everything reaching a back-edge tail without
      passing through the header), merged when they share a header,
    - the loop nesting forest, per-block loop depth, and preheaders.

    This is a pure analysis: it creates no instructions and needs no symbol
    table. It is the shared foundation loop optimizations (LICM, induction
    variables, unrolling) and loop-weighted spill costs will build on. *)

type block = {
  id : int;
  label : string option;  (** label opening the block, if any *)
  start : int;  (** index of the first instruction in the body *)
  len : int;  (** number of instructions in the block *)
  succs : int list;  (** successors, branch target first then fallthrough *)
  preds : int list;
}

type loop = {
  header : int;
  blocks : int list;  (** loop body, ascending block ids, header included *)
  back_edges : (int * int) list;  (** (tail, header) edges forming this loop *)
  parent : int option;  (** enclosing loop, if any *)
  children : int list;  (** directly nested loops, ascending *)
  preheader : int option;
      (** the unique outside predecessor of the header, but only when that
          block's sole successor is the header — the safe place to hoist
          invariant code. [None] means LICM must create a preheader. *)
}

type t = {
  instrs : Tacky.instruction array;  (** the original body *)
  blocks : block array;  (** block 0 is the entry, even without a label *)
  entry : int;
  idom : int array;  (** immediate dominator; -1 for unreachable blocks *)
  dom_children : int list array;  (** dominator tree, children ascending *)
  rpo : int list;  (** reachable blocks in reverse postorder *)
  back_edges : (int * int) list;
  loops : loop array;  (** outermost first (largest body, then header id) *)
  loop_of : int option array;  (** innermost loop containing each block *)
  depth : int array;  (** loop nesting depth per block, 0 outside any loop *)
}

val build : Tacky.instruction list -> t

(** [dominates t a b]: every path from the entry to [b] passes through [a].
    Reflexive; false if either block is unreachable or out of range. *)
val dominates : t -> int -> int -> bool

(** Dominance frontier per block (ascending block ids): where phi nodes go
    for a definition in that block. *)
val dominance_frontiers : t -> int list array

val block_of_label : t -> string -> int option

(** The instructions of a block, in order (a fresh list). *)
val instrs_of_block : t -> block -> Tacky.instruction list

(** A deterministic textual report: blocks, dominators, back edges, loops. *)
val dump : t -> string
