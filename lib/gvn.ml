(* Global value numbering on SSA form. Computations are keyed by operator,
   operand value numbers, and result type. Constants are interned by
   (normalized bits, type) and same-type copies alias their source's number.
   Commutative operands are sorted, catching a+b vs b+a that the syntactic
   CSE misses.

   Availability is scoped to the dominator tree: we walk it in preorder keeping
   a table of (expression -> defining temporary), and undo each block's entries
   on exit. A hit therefore always names a definition that dominates the current
   point, which on SSA means it holds the same value on every path here. The
   redundant instruction becomes a copy of that temporary; the ordinary pipeline
   propagates and removes the dead computation after destruction.

   Memory-backed variables can change between reads, so each read has its own
   number. The address of an object is keyed by its symbol. *)

open Tacky

type key =
  | KUnary of unary_operator * int
  | KBinary of binary_operator * int * int
  | KSignExt of int
  | KZeroExt of int
  | KTrunc of int
  | KAddrOf of string
  | KAddPtr of int * int * int (* ptr, index, pointee scale *)

let commutative = function
  | Add | Multiply | BitAnd | BitOr | BitXor | Equal | NotEqual -> true
  | _ -> false

let optimize (ctx : Context.t) body =
  if body = [] then []
  else
    let cfg = Cfg.build body in
    let arr = cfg.instrs in
    let next = ref 0 in
    let fresh () =
      let v = !next in
      incr next;
      v
    in
    let is_mutable_var = Tacky_opt.is_mutable_var ctx in
    let type_of = type_of_val ctx.symbols in
    let var_vn = Hashtbl.create 64 in
    let const_vn = Hashtbl.create 16 in
    let vn_of_val = function
      | Constant (c, t) -> (
          let c = Types.normalize t c in
          try Hashtbl.find const_vn (c, t)
          with Not_found ->
            let v = fresh () in
            Hashtbl.replace const_vn (c, t) v;
            v)
      | Var s when is_mutable_var s -> fresh ()
      | Var s -> (
          try Hashtbl.find var_vn s
          with Not_found ->
            let v = fresh () in
            Hashtbl.replace var_vn s v;
            v)
    in
    let reusable_dst = function
      | Var s -> not (is_mutable_var s)
      | Constant _ -> false
    in
    let set_vn dst v =
      match dst with Var s -> Hashtbl.replace var_vn s v | Constant _ -> ()
    in
    let table = Hashtbl.create 64 in
    let rec visit b =
      let added = ref [] in
      let blk = cfg.blocks.(b) in
      for i = blk.start to blk.start + blk.len - 1 do
        let ins = arr.(i) in
        let reuse op dst =
          if not (reusable_dst dst) then ins
          else
            let key = (op, type_of dst) in
            match Hashtbl.find_opt table key with
            | Some (earlier, v) ->
                set_vn dst v;
                Copy { src = earlier; dst }
            | None ->
                let v = fresh () in
                set_vn dst v;
                Hashtbl.replace table key (dst, v);
                added := key :: !added;
                ins
        in
        arr.(i) <-
          (match ins with
          | Copy { src; dst } ->
              if reusable_dst dst && type_of src = type_of dst then
                set_vn dst (vn_of_val src);
              ins
          | Unary { op; src; dst } -> reuse (KUnary (op, vn_of_val src)) dst
          | Binary { op; src1; src2; dst } ->
              let a = vn_of_val src1 and b = vn_of_val src2 in
              let a, b = if commutative op && b < a then (b, a) else (a, b) in
              reuse (KBinary (op, a, b)) dst
          | SignExtend { src; dst } -> reuse (KSignExt (vn_of_val src)) dst
          | ZeroExtend { src; dst } -> reuse (KZeroExt (vn_of_val src)) dst
          | Truncate { src; dst } -> reuse (KTrunc (vn_of_val src)) dst
          | AddrOf { src; dst } -> reuse (KAddrOf src) dst
          | AddPtr { ptr; index; scale; dst } ->
              reuse (KAddPtr (vn_of_val ptr, vn_of_val index, scale)) dst
          | _ -> ins)
      done;
      List.iter visit cfg.dom_children.(b);
      List.iter (Hashtbl.remove table) !added
    in
    visit cfg.entry;
    Array.to_list arr
