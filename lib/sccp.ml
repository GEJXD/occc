(* Sparse conditional constant propagation (Wegman–Zadeck) on SSA form.
   Lattice: Unknown (top, optimistic) -> Constant c -> Overdefined (bottom).
   A single instruction worklist re-evaluates definitions when an operand's
   value changes or a new predecessor edge becomes executable; branch edges
   are marked executable only when the condition allows, so unreachable code
   never contributes constants. After convergence, rewrite pure definitions
   and branches proven constant. SSA cleanup removes unreachable blocks and
   repairs their former successors' phi inputs. *)

open Tacky
module IntSet = Set.Make (Int)

type lat = Unknown | Const of Int64.t | Overdefined

let meet a b =
  match (a, b) with
  | Overdefined, _ | _, Overdefined -> Overdefined
  | Unknown, x | x, Unknown -> x
  | Const a, Const b -> if Int64.equal a b then Const a else Overdefined

let vals = function Var x -> [ x ] | Constant _ -> []

let reads_of = function
  | Return o -> Option.fold ~none:[] ~some:vals o
  | Unary { src; _ } | Copy { src; _ } | SignExtend { src; _ }
  | ZeroExtend { src; _ } | Truncate { src; _ } | Load { src; _ } ->
      vals src
  | Binary { src1; src2; _ } -> vals src1 @ vals src2
  | AddrOf { src; _ } -> [ src ]
  | Store { src; dst } -> vals src @ vals dst
  | AddPtr { ptr; index; _ } -> vals ptr @ vals index
  | FunCall { f; args; _ } -> vals f @ List.concat_map vals args
  | JumpIfZero (v, _) | JumpIfNotZero (v, _) -> vals v
  | Phi { sources; _ } -> List.concat_map (fun (_, v) -> vals v) sources
  | Jump _ | Label _ -> []

let instr_dst = function
  | Unary { dst; _ } | Binary { dst; _ } | Copy { dst; _ }
  | SignExtend { dst; _ } | ZeroExtend { dst; _ } | Truncate { dst; _ }
  | AddrOf { dst; _ } | Load { dst; _ } | AddPtr { dst; _ } | FunCall { dst; _ }
  | Phi { dst; _ } ->
      Some dst
  | _ -> None

let is_pure = function
  | Copy _ | Unary _ | Binary _ | SignExtend _ | ZeroExtend _ | Truncate _
  | AddPtr _ | AddrOf _ | Phi _ ->
      true
  | _ -> false

let optimize (ctx : Context.t) body =
  if body = [] then []
  else
    let cfg = Cfg.build body in
    let nb = Array.length cfg.blocks in
    let is_mutable_var = Tacky_opt.is_mutable_var ctx in
    let arr = cfg.instrs in
    let n = Array.length arr in
    let block_of = Array.make n 0 in
    Array.iter
      (fun (b : Cfg.block) ->
        for i = b.start to b.start + b.len - 1 do
          block_of.(i) <- b.id
        done)
      cfg.blocks;
    let block_label b =
      match cfg.blocks.(b).label with
      | Some l -> l
      | None -> ""
    in
    (* def-use chains: each use of a variable re-evaluates when it changes *)
    let uses = Hashtbl.create 64 in
    let defined = Hashtbl.create 64 in
    Array.iteri
      (fun i ins ->
        List.iter
          (fun v ->
            Hashtbl.replace uses v
              (i :: (try Hashtbl.find uses v with Not_found -> [])))
          (reads_of ins);
        match instr_dst ins with
        | Some (Var d) when not (is_mutable_var d) -> Hashtbl.replace defined d ()
        | _ -> ())
      arr;
    let value = Hashtbl.create 64 in
    let get v = try Hashtbl.find value v with Not_found -> Unknown in
    (* Inputs and memory-backed variables are overdefined from entry, even
       when a later instruction assigns directly to a memory-backed variable. *)
    Hashtbl.iter
      (fun v _ -> if not (Hashtbl.mem defined v) then Hashtbl.replace value v Overdefined)
      uses;
    let executable = Array.make nb false in
    let exec_pred = Array.make nb IntSet.empty in
    let wl = Queue.create () in
    let enqueue i = Queue.push i wl in
    let enqueue_block b =
      let blk = cfg.blocks.(b) in
      for i = blk.start to blk.start + blk.len - 1 do
        enqueue i
      done
    in
    let set v l =
      let l =
        if is_mutable_var v then Overdefined
        else
          match l with
          | Const c -> Const (Types.normalize (type_of_val ctx.symbols (Var v)) c)
          | _ -> l
      in
      if get v <> l then begin
        Hashtbl.replace value v l;
        List.iter enqueue (try Hashtbl.find uses v with Not_found -> [])
      end
    in
    let mark_edge p s =
      if not (IntSet.mem p exec_pred.(s)) then begin
        exec_pred.(s) <- IntSet.add p exec_pred.(s);
        if not executable.(s) then begin
          executable.(s) <- true;
          enqueue_block s
        end
        else
          let blk = cfg.blocks.(s) in
          for i = blk.start to blk.start + blk.len - 1 do
            match arr.(i) with Phi _ -> enqueue i | _ -> ()
          done
      end
    in
    let lv = function
      | Constant (c, t) -> Const (Types.normalize t c)
      | Var s -> get s
    in
    let fold_binary op src1 src2 a b =
      let aop = Tacky_opt.to_ast_binop op in
      let t1 = type_of_val ctx.symbols src1
      and t2 = type_of_val ctx.symbols src2 in
      let t =
        if Const_eval.is_shift aop then t1 else Types.common_type ctx.types t1 t2
      in
      let a = Types.normalize t a in
      let b = if Const_eval.is_shift aop then b else Types.normalize t b in
      match Const_eval.eval_binop ctx.types aop a b t with
      | Some r -> Const r
      | None -> Overdefined
    in
    let eval i =
      match arr.(i) with
      | Phi { dst = Var d; sources } ->
          let b = block_of.(i) in
          let v =
            IntSet.fold
              (fun p acc ->
                let sv =
                  try lv (List.assoc (block_label p) sources) with Not_found -> Unknown
                in
                meet acc sv)
              exec_pred.(b) Unknown
          in
          set d v
      | Copy { src; dst = Var d } -> set d (lv src)
      | Unary { op; src; dst = Var d } ->
          let v =
            match lv src with
            | Const c ->
                Const
                  (Const_eval.eval_unop (Tacky_opt.to_ast_unop op) c
                     (type_of_val ctx.symbols src))
            | Overdefined -> Overdefined
            | Unknown -> Unknown
          in
          set d v
      | Binary { op; src1; src2; dst = Var d } ->
          let v =
            match (lv src1, lv src2) with
            | Const a, Const b -> fold_binary op src1 src2 a b
            | Overdefined, _ | _, Overdefined -> Overdefined
            | _ -> Unknown
          in
          set d v
      | SignExtend { src; dst = Var d }
      | ZeroExtend { src; dst = Var d }
      | Truncate { src; dst = Var d } ->
          let v =
            match lv src with
            | Const c -> Const (Types.normalize (type_of_val ctx.symbols (Var d)) c)
            | Overdefined -> Overdefined
            | Unknown -> Unknown
          in
          set d v
      | AddrOf { dst = Var d } | Load { dst = Var d } | AddPtr { dst = Var d }
      | FunCall { dst = Var d } ->
          set d Overdefined
      | _ -> ()
    in
    let taken branch c =
      let zero = Int64.equal c 0L in
      match branch with JumpIfZero _ -> zero | _ -> not zero
    in
    let eval_edges (block : Cfg.block) = function
      | (JumpIfZero (v, l) | JumpIfNotZero (v, l)) as branch -> (
          match lv v with
          | Unknown -> ()
          | Overdefined -> List.iter (mark_edge block.id) block.succs
          | Const c ->
              if taken branch c then
                Option.iter (mark_edge block.id) (Cfg.block_of_label cfg l)
              else if block.id + 1 < nb then mark_edge block.id (block.id + 1))
      | _ -> List.iter (mark_edge block.id) block.succs
    in
    executable.(cfg.entry) <- true;
    enqueue_block cfg.entry;
    while not (Queue.is_empty wl) do
      let i = Queue.pop wl in
      let b = block_of.(i) in
      if executable.(b) then begin
        eval i;
        let block = cfg.blocks.(b) in
        if i = block.start + block.len - 1 then eval_edges block arr.(i)
      end
    done;
    let rewrite_definition ins =
      if is_pure ins then
        match instr_dst ins with
        | Some (Var d) -> (
            match get d with
            | Const c ->
                let t = type_of_val ctx.symbols (Var d) in
                Copy { src = Constant (Types.normalize t c, t); dst = Var d }
            | _ -> ins)
        | _ -> ins
      else ins
    in
    Array.fold_right
      (fun ins tail ->
        match ins with
        | (JumpIfZero (v, l) | JumpIfNotZero (v, l)) as branch -> (
            match lv v with
            | Const c -> if taken branch c then Jump l :: tail else tail
            | _ -> branch :: tail)
        | ins -> rewrite_definition ins :: tail)
      arr []
