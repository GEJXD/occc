(* Graph-coloring register allocation (Briggs-style optimistic coloring).
   Runs on the assembly IR before pseudoregisters are replaced by stack slots:
   colored pseudos become hardware registers, spilled pseudos are left for
   Replace_pseudos to put on the stack. Static variables are memory and are
   never allocated to registers. *)

open Assembly

module Node = struct
  type t = Hard of reg | Pseudo of string

  let compare = compare
end

module NodeSet = Set.Make (Node)
module StringMap = Map.Make (String)
module IntSet = Set.Make (Int)


let k = List.length allocatable_regs

let node_of_operand (ctx : Context.t) = function
  | Reg r -> Some (Node.Hard r)
  | Pseudo s ->
      if Symbols.is_static ctx.symbols s
         || Symbols.is_address_taken ctx.symbols s
         || Types.is_aggregate (Symbols.get ctx.symbols s).t then None
      else Some (Node.Pseudo s)
  | Imm _ | Stack _ | Data _ | Mem _ | GotPCRel _ -> None

let nodes_of_operands (ctx : Context.t) ops =
  List.filter_map (node_of_operand ctx) ops

let ensure_node g n =
  if not (Hashtbl.mem g n) then Hashtbl.replace g n NodeSet.empty

let add_edge g u v =
  if u <> v then begin
    ensure_node g u;
    ensure_node g v;
    Hashtbl.replace g u (NodeSet.add v (Hashtbl.find g u));
    Hashtbl.replace g v (NodeSet.add u (Hashtbl.find g v))
  end

let uses_defs (ctx : Context.t) instr =
  let hard r = Node.Hard r in
  match instr with
  | Mov (_, src, dst) ->
      let mem_use = match src with Mem r -> [ hard r ] | _ -> [] in
      (mem_use @ nodes_of_operands ctx [ src ], nodes_of_operands ctx [ dst ])
  | Unary (_, _, dst) ->
      (nodes_of_operands ctx [ dst ], nodes_of_operands ctx [ dst ])
  | Binary { src; dst; _ } ->
      (nodes_of_operands ctx [ src; dst ], nodes_of_operands ctx [ dst ])
  | Cmp (_, a, b) -> (nodes_of_operands ctx [ a; b ], [])
  | Idiv (_, op) | Div (_, op) ->
      (hard AX :: nodes_of_operands ctx [ op ], [ hard AX; hard DX ])
  | Test (_, op) -> (nodes_of_operands ctx [ op ], [])
  | MulHigh (_, op) | UMulHigh (_, op) ->
      (hard AX :: nodes_of_operands ctx [ op ], [ hard AX; hard DX ])
  | LeaIndexed (base, index, _, dst) ->
      (nodes_of_operands ctx [ base; index ], nodes_of_operands ctx [ dst ])
  | Cdq _ -> ([ hard AX ], [ hard DX ])
  | SignExtend { src; dst; _ } | ZeroExtend { src; dst; _ } ->
      (nodes_of_operands ctx [ src ], nodes_of_operands ctx [ dst ])
  | Movsx (_, _, a, b) | Movzx (_, _, a, b) ->
      (nodes_of_operands ctx [ a ], nodes_of_operands ctx [ b ])
  | Lea (src, dst) ->
      (nodes_of_operands ctx [ src ], nodes_of_operands ctx [ dst ])
  | SetCC (_, op) -> ([], nodes_of_operands ctx [ op ])
  | Push op -> (nodes_of_operands ctx [ op ], [])
  | Ret -> ([ hard AX ], [])
  | Call _ -> ([], List.map hard caller_saved_regs)
  | CallIndirect op ->
      (nodes_of_operands ctx [ op ], List.map hard caller_saved_regs)
  | Jmp _ | JmpCC _ | Label _ | AllocateStack _ | DeallocateStack _ -> ([], [])

(* Backward liveness dataflow over the instruction array. *)
let liveness (ctx : Context.t) instructions =
  let arr = Array.of_list instructions in
  let n = Array.length arr in
  let label_idx =
    Array.fold_left
      (fun (i, acc) instr ->
        match instr with
        | Label l -> (i + 1, StringMap.add l i acc)
        | _ -> (i + 1, acc))
      (0, StringMap.empty) arr
    |> snd
  in
  let succ i =
    let fallthrough = if i + 1 < n then [ i + 1 ] else [] in
    match arr.(i) with
    | Jmp l -> (
        match StringMap.find_opt l label_idx with
        | Some j -> [ j ]
        | None -> fallthrough)
    | JmpCC (_, l) -> (
        match StringMap.find_opt l label_idx with
        | Some j -> j :: fallthrough
        | None -> fallthrough)
    | Ret -> []
    | _ -> fallthrough
  in
  let live_in = Array.make n NodeSet.empty in
  let live_out = Array.make n NodeSet.empty in
  let changed = ref true in
  while !changed do
    changed := false;
    for i = n - 1 downto 0 do
      let out =
        List.fold_left
          (fun acc j -> NodeSet.union acc live_in.(j))
          NodeSet.empty (succ i)
      in
      let uses, defs = uses_defs ctx arr.(i) in
      let ins =
        NodeSet.union (NodeSet.of_list uses)
          (NodeSet.diff out (NodeSet.of_list defs))
      in
      if
        (not (NodeSet.equal out live_out.(i)))
        || not (NodeSet.equal ins live_in.(i))
      then changed := true;
      live_out.(i) <- out;
      live_in.(i) <- ins
    done
  done;
  (arr, live_out)

let build_graph (ctx : Context.t) arr live_out =
  let g = Hashtbl.create 64 in
  (* hardware registers always interfere with one another *)
  let hard_nodes = List.map (fun r -> Node.Hard r) allocatable_regs in
  List.iter (ensure_node g) hard_nodes;
  List.iter
    (fun u -> List.iter (fun v -> add_edge g u v) hard_nodes)
    hard_nodes;
  Array.iteri
    (fun i instr ->
      let uses, defs = uses_defs ctx instr in
      List.iter (ensure_node g) (uses @ defs);
      let out = live_out.(i) in
      (* a Mov's destination need not interfere with its source *)
      let mov_src =
        match instr with Mov (_, src, _) -> node_of_operand ctx src | _ -> None
      in
      List.iter
        (fun d ->
          NodeSet.iter
            (fun l -> if Some l <> mov_src then add_edge g d l)
            out)
        defs)
    arr;
  g

let pseudos_of_graph g =
  Hashtbl.fold
    (fun n _ acc -> match n with Node.Pseudo _ -> n :: acc | _ -> acc)
    g []

(* ---- Aggressive coalescing ----
   Merge copy-related pseudos (Briggs test) so the copy becomes a self-move.
   Only same-size pseudos merge: a shared stack slot is sized by the
   surviving name's type. *)

let rec find uf n =
  match Hashtbl.find_opt uf n with
  | None -> n
  | Some p when p = n -> n
  | Some p ->
      let r = find uf p in
      Hashtbl.replace uf n r;
      r

let coalesce (ctx : Context.t) g arr =
  let uf = Hashtbl.create 64 in
  let adj n = try Hashtbl.find g n with Not_found -> NodeSet.empty in
  let degree n = NodeSet.cardinal (adj n) in
  let same_size a b =
    Types.size ctx.types (Symbols.get ctx.symbols a).t
    = Types.size ctx.types (Symbols.get ctx.symbols b).t
  in
  let movs =
    Array.to_list arr
    |> List.filter_map (fun instr ->
           match instr with
           | Mov (_, Pseudo a, Pseudo b) when a <> b -> (
               match (node_of_operand ctx (Pseudo a), node_of_operand ctx (Pseudo b)) with
               | Some na, Some nb when same_size a b -> Some (na, nb)
               | _ -> None)
           | _ -> None)
  in
  let merge u v =
    if NodeSet.mem v (adj u) then false (* simultaneously live: never merge *)
    else begin
      let nbrs =
        NodeSet.union (adj u) (adj v) |> NodeSet.remove u |> NodeSet.remove v
      in
      (* hardware neighbors always constrain the merged node *)
      let significant =
        NodeSet.fold
          (fun w acc ->
            match w with
            | Node.Hard _ -> acc + 1
            | Node.Pseudo _ -> if degree w >= k then acc + 1 else acc)
          nbrs 0
      in
      if significant < k then begin
        Hashtbl.replace uf v u;
        Hashtbl.replace g u nbrs;
        Hashtbl.remove g v;
        NodeSet.iter
          (fun w ->
            let ws = Hashtbl.find g w in
            Hashtbl.replace g w (NodeSet.add u (NodeSet.remove v ws)))
          nbrs;
        true
      end
      else false
    end
  in
  let changed = ref true in
  while !changed do
    changed := false;
    List.iter
      (fun (a, b) ->
        let ra, rb = (find uf a, find uf b) in
        if ra <> rb && merge ra rb then changed := true)
      movs
  done;
  uf

(* Loop nesting depth per instruction, used to weight spill costs so values
   live inside hot loops are spilled last. Mirrors Cfg's block / dominator /
   natural-loop analysis at the assembly level (codegen keeps the TACKY
   control-flow shape). *)
let loop_depths arr =
  let n = Array.length arr in
  if n = 0 then [||]
  else
    let is_term = function Jmp _ | JmpCC _ | Ret -> true | _ -> false in
    let starts = ref [] in
    let cur = ref 0 in
    for i = 1 to n - 1 do
      if (match arr.(i) with Label _ -> true | _ -> false) || is_term arr.(i - 1)
      then begin
        starts := !cur :: !starts;
        cur := i
      end
    done;
    starts := !cur :: !starts;
    let ranges =
      let rec go acc = function
        | [] -> List.rev acc
        | [ s ] -> List.rev ((s, n - s) :: acc)
        | s :: (s2 :: _ as rest) -> go ((s, s2 - s) :: acc) rest
      in
      go [] (List.rev !starts)
    in
    let nb = List.length ranges in
    let block_of = Array.make n 0 in
    let label_id = Hashtbl.create 16 in
    let blocks =
      Array.of_list
        (List.mapi
           (fun id (s, l) ->
             (match arr.(s) with
             | Label lb -> Hashtbl.replace label_id lb id
             | _ -> ());
             for i = s to s + l - 1 do
               block_of.(i) <- id
             done;
             (s, l))
           ranges)
    in
    let target l =
      match Hashtbl.find_opt label_id l with Some j -> [ j ] | None -> []
    in
    let fall id = if id + 1 < nb then [ id + 1 ] else [] in
    let succs =
      Array.mapi
        (fun id (s, l) ->
          let raw =
            match arr.(s + l - 1) with
            | Jmp l -> target l
            | JmpCC (_, l) -> target l @ fall id
            | Ret -> []
            | _ -> fall id
          in
          List.fold_left
            (fun acc x -> if List.mem x acc then acc else acc @ [ x ])
            [] raw)
        blocks
    in
    let preds = Array.make nb [] in
    Array.iteri
      (fun id ss -> List.iter (fun j -> preds.(j) <- id :: preds.(j)) ss)
      succs;
    let po_num = Array.make nb (-1) in
    let visited = Array.make nb false in
    let counter = ref 0 in
    let order = ref [] in
    let stack = ref [ (0, false) ] in
    visited.(0) <- true;
    while !stack <> [] do
      match !stack with
      | [] -> ()
      | (u, exp) :: rest ->
          stack := rest;
          if exp then begin
            po_num.(u) <- !counter;
            incr counter;
            order := u :: !order
          end
          else begin
            stack := (u, true) :: !stack;
            List.iter
              (fun v ->
                if not visited.(v) then begin
                  visited.(v) <- true;
                  stack := (v, false) :: !stack
                end)
              succs.(u)
          end
    done;
    let rpo = List.rev !order in
    let idom = Array.make nb (-1) in
    idom.(0) <- 0;
    let rec intersect a b =
      if a = b then a
      else if po_num.(a) < po_num.(b) then intersect idom.(a) b
      else intersect a idom.(b)
    in
    let changed = ref true in
    while !changed do
      changed := false;
      List.iter
        (fun b ->
          if b <> 0 then
            match List.filter (fun p -> idom.(p) <> -1) preds.(b) with
            | [] -> ()
            | p0 :: rest ->
                let d = List.fold_left intersect p0 rest in
                if idom.(b) <> d then begin
                  idom.(b) <- d;
                  changed := true
                end)
        rpo
    done;
    let dominates h x =
      let rec up y =
        if y = h then true
        else if y = 0 || idom.(y) = -1 || idom.(y) = y then false
        else up idom.(y)
      in
      idom.(x) <> -1 && up x
    in
    (* natural loops merged by header; a block's depth is the number of loops
       containing it *)
    let bodies = Hashtbl.create 4 in
    for u = 0 to nb - 1 do
      if idom.(u) <> -1 then
        List.iter
          (fun v ->
            if dominates v u then begin
              let body = ref (IntSet.singleton v) in
              let stk = ref (if u = v then [] else [ u ]) in
              if u <> v then body := IntSet.add u !body;
              while !stk <> [] do
                match !stk with
                | [] -> ()
                | m :: rest ->
                    stk := rest;
                    List.iter
                      (fun p ->
                        if not (IntSet.mem p !body) then begin
                          body := IntSet.add p !body;
                          stk := p :: !stk
                        end)
                      preds.(m)
              done;
              let prev =
                try Hashtbl.find bodies v with Not_found -> IntSet.empty
              in
              Hashtbl.replace bodies v (IntSet.union prev !body)
            end)
          succs.(u)
    done;
    let depth_block = Array.make nb 0 in
    Hashtbl.iter
      (fun _ body ->
        IntSet.iter (fun b -> depth_block.(b) <- depth_block.(b) + 1) body)
      bodies;
    Array.init n (fun i -> depth_block.(block_of.(i)))

(* Use/def frequency per pseudo, weighted by 10^loop_depth so that spilling a
   value used in a hot loop costs far more than spilling one used once. *)
let spill_costs (ctx : Context.t) arr =
  let depths = loop_depths arr in
  let tbl = Hashtbl.create 64 in
  let bump i n =
    match n with
    | Node.Pseudo _ ->
        let w = 10.0 ** float_of_int depths.(i) in
        Hashtbl.replace tbl n
          (w +. try Hashtbl.find tbl n with Not_found -> 0.0)
    | Node.Hard _ -> ()
  in
  Array.iteri
    (fun i instr ->
      let uses, defs = uses_defs ctx instr in
      List.iter (bump i) uses;
      List.iter (bump i) defs)
    arr;
  fun n -> try Hashtbl.find tbl n with Not_found -> 0.0

(* Briggs optimistic coloring: simplify low-degree nodes, optimistically
   remove high-degree ones, then select colors in reverse order. Nodes that
   still cannot be colored are spilled. *)
let color ~cost g pseudos =
  let removed = Hashtbl.create 16 in
  let degree n =
    NodeSet.fold
      (fun m acc -> if Hashtbl.mem removed m then acc else acc + 1)
      (Hashtbl.find g n) 0
  in
  let stack = ref [] in
  let remaining = ref pseudos in
  let remove n =
    Hashtbl.replace removed n ();
    stack := n :: !stack;
    remaining := List.filter (fun x -> x <> n) !remaining
  in
  while !remaining <> [] do
    match List.find_opt (fun n -> degree n < k) !remaining with
    | Some n -> remove n
    | None ->
        (* spill the cheapest node relative to its degree, not the widest *)
        let metric n = cost n /. float_of_int (degree n + 1) in
        let n =
          List.fold_left
            (fun a b -> if metric b < metric a then b else a)
            (List.hd !remaining) !remaining
        in
        remove n
  done;
  let colors = Hashtbl.create 16 in
  let neighbor_colors n =
    NodeSet.fold
      (fun m acc ->
        match m with
        | Node.Hard r -> r :: acc
        | Node.Pseudo _ -> (
            match Hashtbl.find_opt colors m with
            | Some c -> c :: acc
            | None -> acc))
      (Hashtbl.find g n) []
  in
  List.iter
    (fun n ->
      let used = neighbor_colors n in
      match
        List.find_opt (fun r -> not (List.mem r used)) allocatable_regs
      with
      | Some r -> Hashtbl.replace colors n r
      | None -> ())
    !stack;
  colors

let rewrite_operand uf colors = function
  | Pseudo s -> (
      match find uf (Node.Pseudo s) with
      | Node.Pseudo r as rep -> (
          match Hashtbl.find_opt colors rep with
          | Some reg -> Reg reg
          | None -> Pseudo r)
      | Node.Hard _ -> Pseudo s)
  | other -> other

let rewrite_instruction uf colors instr =
  let f = rewrite_operand uf colors in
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
  | Lea (a, b) -> Lea (f a, f b)
  | Push a -> Push (f a)
  | CallIndirect a -> CallIndirect (f a)
  | Test (s, a) -> Test (s, f a)
  | MulHigh (s, a) -> MulHigh (s, f a)
  | UMulHigh (s, a) -> UMulHigh (s, f a)
  | LeaIndexed (a, b, s, c) -> LeaIndexed (f a, f b, s, f c)
  | (Jmp _ | JmpCC _ | Label _ | Cdq _ | AllocateStack _ | DeallocateStack _
    | Call _ | Ret) as i ->
      i

let node_name = function
  | Node.Hard r -> Emit.show_reg Assembly.Longword r
  | Node.Pseudo s -> s

let dump_dot filename g =
  let chan = open_out filename in
  Printf.fprintf chan "graph interference {\n";
  Hashtbl.iter
    (fun u nbrs ->
      NodeSet.iter
        (fun v ->
          if u < v then
            Printf.fprintf chan "  \"%s\" -- \"%s\";\n" (node_name u)
              (node_name v))
        nbrs)
    g;
  Printf.fprintf chan "}\n";
  close_out chan

let allocate_function (ctx : Context.t) ?dot instructions =
  let arr, live_out = liveness ctx instructions in
  let g = build_graph ctx arr live_out in
  let uf = coalesce ctx g arr in
  let pseudos = pseudos_of_graph g in
  let colors = color ~cost:(spill_costs ctx arr) g pseudos in
  (match dot with Some f -> dump_dot f g | None -> ());
  List.map (rewrite_instruction uf colors) instructions

let allocate_program (ctx : Context.t) ?dump_prefix (Program top_levels) =
  Program
    (List.map
       (function
         | Function f ->
             let dot =
               match dump_prefix with
               | Some prefix when ctx.settings.debug ->
                   Some
                     (Filename.chop_extension prefix ^ "." ^ f.name
                    ^ ".regalloc.dot")
               | _ -> None
             in
             Function
               { f with instructions = allocate_function ctx ?dot f.instructions }
         | StaticVariable _ as sv -> sv)
       top_levels)