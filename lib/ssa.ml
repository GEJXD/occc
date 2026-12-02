(* SSA construction (phi placement at dominance frontiers + dominator-tree
   renaming) and destruction (critical-edge splitting + parallel-copy
   lowering). See ssa.mli. Address-taken and static variables stay in memory
   and are never renamed. *)

open Tacky
module IntSet = Set.Make (Int)
module StringSet = Set.Make (String)

let make_temp (ctx : Context.t) t =
  let n = Unique_ids.make_temporary ctx.ids in
  Symbols.add_automatic_var ctx.symbols n ~t;
  n

let instr_dst = function
  | Unary { dst; _ } | Binary { dst; _ } | Copy { dst; _ }
  | SignExtend { dst; _ } | ZeroExtend { dst; _ } | Truncate { dst; _ }
  | AddrOf { dst; _ } | Load { dst; _ } | AddPtr { dst; _ } | FunCall { dst; _ }
  | Phi { dst; _ } ->
      Some dst
  | _ -> None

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

let renamable (ctx : Context.t) params v =
  if Symbols.is_address_taken ctx.symbols v then false
  else
    let is_local =
      List.mem v params
      ||
      match Symbols.get_opt ctx.symbols v with
      | Some { attrs = Symbols.LocalAttr; _ } -> true
      | _ -> false
    in
    if not is_local then false
    else
      match Symbols.get_opt ctx.symbols v with
      | Some { t; _ } -> not (Types.is_aggregate t)
      | None -> true

(* ---- construction ---- *)

let construct (ctx : Context.t) params body =
  if body = [] then []
  else
    let cfg0 = Cfg.build body in
    (* A back-edge to the first block needs a separate entry edge. Bind
       incoming parameters there once, before entering the loop. *)
    let split_entry = cfg0.blocks.(cfg0.entry).preds <> [] in
    let prepend_param_copies tail =
      List.fold_right
        (fun p tail ->
          if renamable ctx params p then Copy { src = Var p; dst = Var p } :: tail
          else tail)
        params tail
    in
    let norm =
      Array.fold_right
        (fun (b : Cfg.block) tail ->
          let label, first =
            match cfg0.instrs.(b.start) with
            | Label l -> (l, b.start + 1)
            | _ -> (Unique_ids.make_label ctx.ids "ssa_blk", b.start)
          in
          let rest = ref tail in
          for i = b.start + b.len - 1 downto first do
            rest := cfg0.instrs.(i) :: !rest
          done;
          let rest =
            if b.id = cfg0.entry && not split_entry then prepend_param_copies !rest
            else !rest
          in
          Label label :: rest)
        cfg0.blocks []
    in
    let norm =
      if split_entry then
        Label (Unique_ids.make_label ctx.ids "ssa_entry") :: prepend_param_copies norm
      else norm
    in
    let cfg = Cfg.build norm in
    let nb = Array.length cfg.blocks in
    let df = Cfg.dominance_frontiers cfg in
    let labels =
      Array.map
        (fun (b : Cfg.block) ->
          match b.label with
          | Some l -> l
          | None -> failwith "Internal error: ssa unlabeled block")
        cfg.blocks
    in
    let preds = Array.map (fun (b : Cfg.block) -> b.preds) cfg.blocks in
    let succs = Array.map (fun (b : Cfg.block) -> b.succs) cfg.blocks in
    let instrs =
      Array.map
        (fun b ->
          match Cfg.instrs_of_block cfg b with
          | Label _ :: r -> r
          | r -> r)
        cfg.blocks
    in
    (* Liveness (backward dataflow) for pruned SSA: only place a phi for v where
       v is live-in. Otherwise loop-local temporaries get phis with undefined
       preheader sources, which out-of-SSA lowers into dead copy cycles that
       survive DSE and inflate register pressure. *)
    let use = Array.make nb StringSet.empty in
    let def = Array.make nb StringSet.empty in
    Array.iteri
      (fun b ins ->
        let defined = ref StringSet.empty in
        List.iter
          (fun i ->
            List.iter
              (fun v ->
                if renamable ctx params v && not (StringSet.mem v !defined) then
                  use.(b) <- StringSet.add v use.(b))
              (reads_of i);
            match instr_dst i with
            | Some (Var v) when renamable ctx params v ->
                defined := StringSet.add v !defined;
                def.(b) <- StringSet.add v def.(b)
            | _ -> ())
          ins)
      instrs;
    let live_in = Array.make nb StringSet.empty in
    let changed = ref true in
    while !changed do
      changed := false;
      for b = nb - 1 downto 0 do
        let out =
          List.fold_left
            (fun acc s -> StringSet.union acc live_in.(s))
            StringSet.empty succs.(b)
        in
        let ins = StringSet.union use.(b) (StringSet.diff out def.(b)) in
        if not (StringSet.equal ins live_in.(b)) then begin
          live_in.(b) <- ins;
          changed := true
        end
      done
    done;
    (* blocks defining each renamable variable *)
    let defs = Hashtbl.create 16 in
    Array.iteri
      (fun b ins ->
        List.iter
          (fun i ->
            match instr_dst i with
            | Some (Var v) when renamable ctx params v ->
                let s =
                  try Hashtbl.find defs v with Not_found -> IntSet.empty
                in
                Hashtbl.replace defs v (IntSet.add b s)
            | _ -> ())
          ins)
      instrs;
    (* place phis at iterated dominance frontiers of the definitions *)
    let phi_blocks = Array.make nb [] in
    let placed = Hashtbl.create 16 in
    Hashtbl.iter
      (fun v defset ->
        let wl = Queue.create () in
        IntSet.iter (fun b -> Queue.push b wl) defset;
        while not (Queue.is_empty wl) do
          let b = Queue.pop wl in
          List.iter
            (fun m ->
              if not (Hashtbl.mem placed (v, m)) && StringSet.mem v live_in.(m) then begin
                Hashtbl.replace placed (v, m) ();
                let sources =
                  List.map (fun p -> (labels.(p), Var v)) preds.(m)
                in
                phi_blocks.(m) <- Phi { dst = Var v; sources } :: phi_blocks.(m);
                Queue.push m wl
              end)
            df.(b)
        done)
      defs;
    (* rename via dominator-tree preorder, a stack of versions per variable *)
    let stacks = Hashtbl.create 16 in
    let counter = Hashtbl.create 16 in
    let push v n =
      Hashtbl.replace stacks v
        (n :: (try Hashtbl.find stacks v with Not_found -> []))
    in
    let pop v =
      match Hashtbl.find_opt stacks v with
      | Some (_ :: r) -> Hashtbl.replace stacks v r
      | _ -> ()
    in
    let top v =
      match Hashtbl.find_opt stacks v with Some (x :: _) -> x | _ -> v
    in
    let fresh v =
      let c = try Hashtbl.find counter v with Not_found -> 0 in
      Hashtbl.replace counter v (c + 1);
      let n = v ^ "." ^ string_of_int c in
      Symbols.add_automatic_var ctx.symbols n ~t:(Symbols.get ctx.symbols v).t;
      push v n;
      n
    in
    let rv = function
      | Var v -> if renamable ctx params v then Var (top v) else Var v
      | c -> c
    in
    let rename_def pushed dst =
      match dst with
      | Var v when renamable ctx params v ->
          let n = fresh v in
          pushed := v :: !pushed;
          Var n
      | _ -> dst
    in
    let rename_instr pushed ins =
      match ins with
      | Return v -> Return (Option.map rv v)
      | Unary { op; src; dst } ->
          let src = rv src in
          Unary { op; src; dst = rename_def pushed dst }
      | Binary { op; src1; src2; dst } ->
          let src1 = rv src1 and src2 = rv src2 in
          Binary { op; src1; src2; dst = rename_def pushed dst }
      | Copy { src; dst } ->
          let src = rv src in
          Copy { src; dst = rename_def pushed dst }
      | SignExtend { src; dst } ->
          let src = rv src in
          SignExtend { src; dst = rename_def pushed dst }
      | ZeroExtend { src; dst } ->
          let src = rv src in
          ZeroExtend { src; dst = rename_def pushed dst }
      | Truncate { src; dst } ->
          let src = rv src in
          Truncate { src; dst = rename_def pushed dst }
      | AddrOf { src; dst } -> AddrOf { src; dst = rename_def pushed dst }
      | Load { src; dst } ->
          let src = rv src in
          Load { src; dst = rename_def pushed dst }
      | Store { src; dst } ->
          let src = rv src and dst = rv dst in
          Store { src; dst }
      | AddPtr { ptr; index; scale; dst } ->
          let ptr = rv ptr and index = rv index in
          AddPtr { ptr; index; scale; dst = rename_def pushed dst }
      | FunCall { f; args; dst } ->
          let f = rv f and args = List.map rv args in
          FunCall { f; args; dst = rename_def pushed dst }
      | JumpIfZero (v, l) -> JumpIfZero (rv v, l)
      | JumpIfNotZero (v, l) -> JumpIfNotZero (rv v, l)
      | Jump _ | Label _ | Phi _ -> ins
    in
    let rec rename_block b =
      let pushed = ref [] in
      phi_blocks.(b) <-
        List.map
          (function
            | Phi { dst = Var v; sources } when renamable ctx params v ->
                let n = fresh v in
                pushed := v :: !pushed;
                Phi { dst = Var n; sources }
            | p -> p)
          phi_blocks.(b);
      instrs.(b) <- List.map (rename_instr pushed) instrs.(b);
      List.iter
        (fun s ->
          phi_blocks.(s) <-
            List.map
              (function
                | Phi { dst; sources } ->
                    Phi
                      { dst;
                        sources =
                          List.map
                            (fun (l, v) ->
                              if l = labels.(b) then (l, rv v) else (l, v))
                            sources }
                | p -> p)
              phi_blocks.(s))
        succs.(b);
      List.iter rename_block cfg.dom_children.(b);
      List.iter pop !pushed
    in
    List.iter (fun p -> if renamable ctx params p then push p p) params;
    rename_block cfg.entry;
    let out = ref [] in
    for b = nb - 1 downto 0 do
      out := Label labels.(b) :: (phi_blocks.(b) @ (instrs.(b) @ !out))
    done;
    !out

(* ---- cleanup while definitions are still unique ---- *)

let substitute_uses use = function
  | Return v -> Return (Option.map use v)
  | Unary { op; src; dst } -> Unary { op; src = use src; dst }
  | Binary { op; src1; src2; dst } -> Binary { op; src1 = use src1; src2 = use src2; dst }
  | Copy { src; dst } -> Copy { src = use src; dst }
  | SignExtend { src; dst } -> SignExtend { src = use src; dst }
  | ZeroExtend { src; dst } -> ZeroExtend { src = use src; dst }
  | Truncate { src; dst } -> Truncate { src = use src; dst }
  | Load { src; dst } -> Load { src = use src; dst }
  | Store { src; dst } -> Store { src = use src; dst = use dst }
  | AddPtr { ptr; index; scale; dst } -> AddPtr { ptr = use ptr; index = use index; scale; dst }
  | FunCall { f; args; dst } -> FunCall { f = use f; args = List.map use args; dst }
  | JumpIfZero (v, l) -> JumpIfZero (use v, l)
  | JumpIfNotZero (v, l) -> JumpIfNotZero (use v, l)
  | Phi { dst; sources } -> Phi { dst; sources = List.map (fun (l, v) -> (l, use v)) sources }
  | (AddrOf _ | Jump _ | Label _) as ins -> ins

let prune_cfg body =
  let cfg = Cfg.build body in
  let reachable id = cfg.idom.(id) <> -1 in
  Array.fold_right
    (fun (block : Cfg.block) tail ->
      if not (reachable block.id) then tail
      else
        let predecessors = lazy (List.filter_map
          (fun p -> if reachable p then cfg.blocks.(p).label else None)
          block.preds)
        in
        let tail = ref tail in
        for i = block.start + block.len - 1 downto block.start do
          let ins =
            match cfg.instrs.(i) with
            | Phi { dst; sources } ->
                let preds = Lazy.force predecessors in
                Phi { dst; sources = List.filter (fun (l, _) -> List.mem l preds) sources }
            | ins -> ins
          in
          tail := ins :: !tail
        done;
        !tail)
    cfg.blocks []

let simplify_phis ctx body =
  let phis = List.filter_map (function
    | Phi { dst = Var name; sources } -> Some (name, sources)
    | _ -> None) body
  in
  let replacements = Hashtbl.create 16 in
  let rec resolve = function
    | Var name as original -> (
        match Hashtbl.find_opt replacements name with
        | Some src -> resolve src
        | None -> original)
    | constant -> constant
  in
  let rec common dst candidate = function
    | [] -> candidate
    | (_, src) :: rest ->
        let src = resolve src in
        if src = dst then common dst candidate rest
        else
          match candidate with
          | None -> common dst (Some src) rest
          | Some previous when previous = src -> common dst candidate rest
          | Some _ -> None
  in
  let changed = ref true in
  while !changed do
    changed := false;
    List.iter
      (fun (name, sources) ->
        if not (Hashtbl.mem replacements name) then
          match common (Var name) None sources with
          | Some src when (match src with Constant _ -> true | Var v -> renamable ctx [] v) ->
              Hashtbl.add replacements name src;
              changed := true
          | _ -> ())
      phis
  done;
  if Hashtbl.length replacements = 0 then body
  else
    List.filter_map (function
      | Phi { dst = Var name; _ } when Hashtbl.mem replacements name -> None
      | ins -> Some (substitute_uses resolve ins)) body

let eliminate_dead_defs ctx body =
  let arr = Array.of_list body in
  let definitions = Hashtbl.create 64 in
  let live = Array.make (Array.length arr) false in
  let work = Queue.create () in
  let mark i =
    if not live.(i) then begin
      live.(i) <- true;
      Queue.push i work
    end
  in
  let removable = function
    | Binary { op = (Divide | Mod); _ } -> false
    | Unary _ | Binary _ | Copy _ | SignExtend _ | ZeroExtend _ | Truncate _
    | AddrOf _ | AddPtr _ | Phi _ -> true
    | _ -> false
  in
  Array.iteri
    (fun i ins ->
      match instr_dst ins with
      | Some (Var v) when removable ins && renamable ctx [] v ->
          Hashtbl.replace definitions v i
      | _ -> mark i)
    arr;
  while not (Queue.is_empty work) do
    let ins = arr.(Queue.pop work) in
    List.iter (fun v -> Option.iter mark (Hashtbl.find_opt definitions v)) (reads_of ins)
  done;
  let out = ref [] in
  for i = Array.length arr - 1 downto 0 do
    if live.(i) then out := arr.(i) :: !out
  done;
  !out

let cleanup ctx body =
  body |> prune_cfg |> simplify_phis ctx |> eliminate_dead_defs ctx

(* ---- labeled edges and out-of-SSA lowering ---- *)

let is_term = function
  | Jump _ | JumpIfZero _ | JumpIfNotZero _ | Return _ -> true
  | _ -> false

let split_blocks body =
  let blocks = ref [] in
  let cur = ref None in
  let ins = ref [] in
  List.iter
    (fun i ->
      match i with
      | Label l ->
          (match !cur with
          | Some pl -> blocks := (pl, List.rev !ins) :: !blocks
          | None -> ());
          cur := Some l;
          ins := []
      | _ -> ins := i :: !ins)
    body;
  (match !cur with
  | Some pl -> blocks := (pl, List.rev !ins) :: !blocks
  | None -> ());
  List.rev !blocks

let last_instr = function
  | [] -> None
  | first :: rest -> Some (List.fold_left (fun _ ins -> ins) first rest)

let block_layout blocks =
  let count = Array.length blocks in
  let labels = Hashtbl.create count in
  Array.iteri (fun i (label, _) -> Hashtbl.add labels label i) blocks;
  let index label = Hashtbl.find labels label in
  let successors i =
    let fall = if i + 1 < count then [ i + 1 ] else [] in
    match last_instr (snd blocks.(i)) with
    | Some (Jump label) -> [ index label ]
    | Some (JumpIfZero (_, label) | JumpIfNotZero (_, label)) ->
        let target = index label in
        if List.mem target fall then fall else target :: fall
    | Some (Return _) -> []
    | _ -> fall
  in
  (index, successors)

let flatten_blocks blocks =
  Array.fold_right (fun (label, ins) tail -> Label label :: (ins @ tail)) blocks []

let insert_before_terminator ins additions =
  if additions = [] then ins
  else
    match List.rev ins with
    | last :: rest when is_term last -> List.rev_append rest (additions @ [ last ])
    | _ -> ins @ additions

let split_edge ctx blocks pred succ instructions =
  let edge = Unique_ids.make_label ctx.Context.ids "ssa_edge" in
  let from_label, from_code = blocks.(pred) in
  let to_label = fst blocks.(succ) in
  let targets_succ =
    match last_instr from_code with
    | Some (Jump label | JumpIfZero (_, label) | JumpIfNotZero (_, label)) -> label = to_label
    | _ -> false
  in
  let rename_source = function
    | Phi { dst; sources } ->
        let sources = List.map (fun (l, v) -> ((if l = from_label then edge else l), v)) sources in
        Phi { dst; sources }
    | ins -> ins
  in
  let retarget = function
    | Jump l when l = to_label -> Jump edge
    | JumpIfZero (v, l) when l = to_label -> JumpIfZero (v, edge)
    | JumpIfNotZero (v, l) when l = to_label -> JumpIfNotZero (v, edge)
    | ins -> ins
  in
  let count = Array.length blocks in
  (* Keep layout edges intact. A split target edge can be appended, while a
     split fallthrough edge must immediately follow its predecessor. *)
  let position = if targets_succ then count else pred + 1 in
  let edge_block = (edge, instructions @ [ Jump to_label ]) in
  let updated = Array.init (count + 1) (fun i ->
    if i = position then edge_block
    else
      let i = if i < position then i else i - 1 in
      let label, ins = blocks.(i) in
      let ins = if i = succ then List.map rename_source ins else ins in
      let ins = if i = pred && targets_succ then List.map retarget ins else ins in
      (label, ins))
  in
  (updated, edge)

let insert_on_edge ctx body ~pred ~succ instructions =
  let blocks = Array.of_list (split_blocks body) in
  let index, successors = block_layout blocks in
  let p = index pred and s = index succ in
  if successors p = [ s ] then begin
    let label, ins = blocks.(p) in
    blocks.(p) <- (label, insert_before_terminator ins instructions);
    (flatten_blocks blocks, label)
  end else
    let blocks, edge = split_edge ctx blocks p s instructions in
    (flatten_blocks blocks, edge)

(* Sequentialize a parallel copy group (dst, src), breaking cycles with a
   temporary so swaps lower correctly. *)
let sequentialize (ctx : Context.t) copies =
  let out = ref [] in
  let rem = ref copies in
  while !rem <> [] do
    let srcs = List.map snd !rem in
    match List.find_opt (fun (d, _) -> not (List.mem d srcs)) !rem with
    | Some (d, s) ->
        out := Copy { src = s; dst = d } :: !out;
        rem := List.filter (fun c -> c <> (d, s)) !rem
    | None -> (
        match !rem with
        | (d, s) :: _ ->
            let t = make_temp ctx (type_of_val ctx.symbols d) in
            out := Copy { src = s; dst = Var t } :: !out;
            rem :=
              List.map
                (fun (d', s') -> (d', if s' = s then Var t else s'))
                !rem
        | [] -> ())
  done;
  List.rev !out

let destroy (ctx : Context.t) body =
  if body = [] then []
  else
    let blocks = ref (Array.of_list (split_blocks body)) in
    (* Split critical edges into phi blocks so their copies run only on
       the intended edge. *)
    let changed = ref true in
    while !changed do
      changed := false;
      let _, successors = block_layout !blocks in
      let nb = Array.length !blocks in
      let succs = Array.init nb successors in
      let pred_count = Array.make nb 0 in
      Array.iter (List.iter (fun s -> pred_count.(s) <- pred_count.(s) + 1)) succs;
      let edge = ref None in
      for p = 0 to nb - 1 do
        if !edge = None && List.length succs.(p) > 1 then
          List.iter
            (fun s ->
              if !edge = None && pred_count.(s) > 1
                 && List.exists (function Phi _ -> true | _ -> false) (snd !blocks.(s))
              then edge := Some (p, s))
            succs.(p)
      done;
      match !edge with
      | None -> ()
      | Some (p, s) ->
          changed := true;
          blocks := fst (split_edge ctx !blocks p s [])
    done;
    (* lower phis: copies into each predecessor, sequentialized per block *)
    let idx, _ = block_layout !blocks in
    let nb = Array.length !blocks in
    let copies = Array.make nb [] in
    Array.iteri
      (fun _s (_sl, ins) ->
        List.iter
          (function
            | Phi { dst; sources } ->
                List.iter
                  (fun (li, vi) ->
                    let p = idx li in
                    copies.(p) <- (dst, vi) :: copies.(p))
                  sources
            | _ -> ())
          ins)
      !blocks;
    let result =
      Array.mapi
        (fun i (l, ins) ->
          let no_phi = List.filter (function Phi _ -> false | _ -> true) ins in
          let cs = sequentialize ctx copies.(i) in
          (l, insert_before_terminator no_phi cs))
        !blocks
    in
    flatten_blocks result
