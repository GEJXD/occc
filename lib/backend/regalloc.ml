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


let k = List.length allocatable_regs

let node_of_operand = function
  | Reg r -> Some (Node.Hard r)
  | Pseudo s -> if Symbols.is_static s then None else Some (Node.Pseudo s)
  | Imm _ | Stack _ | Data _ -> None

let nodes_of_operands ops = List.filter_map node_of_operand ops

let ensure_node g n =
  if not (Hashtbl.mem g n) then Hashtbl.replace g n NodeSet.empty

let add_edge g u v =
  if u <> v then begin
    ensure_node g u;
    ensure_node g v;
    Hashtbl.replace g u (NodeSet.add v (Hashtbl.find g u));
    Hashtbl.replace g v (NodeSet.add u (Hashtbl.find g v))
  end

let uses_defs instr =
  let hard r = Node.Hard r in
  match instr with
  | Mov (src, dst) -> (nodes_of_operands [ src ], nodes_of_operands [ dst ])
  | Unary (_, dst) -> (nodes_of_operands [ dst ], nodes_of_operands [ dst ])
  | Binary { src; dst; _ } ->
      (nodes_of_operands [ src; dst ], nodes_of_operands [ dst ])
  | Cmp (a, b) -> (nodes_of_operands [ a; b ], [])
  | Idiv op -> (hard AX :: nodes_of_operands [ op ], [ hard AX; hard DX ])
  | Cdq -> ([ hard AX ], [ hard DX ])
  | SetCC (_, op) -> ([], nodes_of_operands [ op ])
  | Push op -> (nodes_of_operands [ op ], [])
  | Ret -> ([ hard AX ], [])
  | Call _ -> ([], List.map hard caller_saved_regs)
  | Jmp _ | JmpCC _ | Label _ | AllocateStack _ | DeallocateStack _ -> ([], [])

(* Backward liveness dataflow over the instruction array. *)
let liveness instructions =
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
      let uses, defs = uses_defs arr.(i) in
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

let build_graph arr live_out =
  let g = Hashtbl.create 64 in
  (* hardware registers always interfere with one another *)
  let hard_nodes = List.map (fun r -> Node.Hard r) allocatable_regs in
  List.iter (ensure_node g) hard_nodes;
  List.iter
    (fun u -> List.iter (fun v -> add_edge g u v) hard_nodes)
    hard_nodes;
  Array.iteri
    (fun i instr ->
      let uses, defs = uses_defs instr in
      List.iter (ensure_node g) (uses @ defs);
      let out = live_out.(i) in
      (* a Mov's destination need not interfere with its source *)
      let mov_src =
        match instr with Mov (src, _) -> node_of_operand src | _ -> None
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

(* Briggs optimistic coloring: simplify low-degree nodes, optimistically
   remove high-degree ones, then select colors in reverse order. Nodes that
   still cannot be colored are spilled. *)
let color g pseudos =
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
        let n =
          List.fold_left
            (fun a b -> if degree b > degree a then b else a)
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

let rewrite_operand colors = function
  | Pseudo s as op -> (
      match Hashtbl.find_opt colors (Node.Pseudo s) with
      | Some r -> Reg r
      | None -> op)
  | other -> other

let rewrite_instruction colors instr =
  let f = rewrite_operand colors in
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

let node_name = function
  | Node.Hard r -> Emit.show_reg r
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

let allocate_function ?dot instructions =
  let arr, live_out = liveness instructions in
  let g = build_graph arr live_out in
  let pseudos = pseudos_of_graph g in
  let colors = color g pseudos in
  (match dot with Some f -> dump_dot f g | None -> ());
  List.map (rewrite_instruction colors) instructions

let allocate_program ?dump_prefix (Program top_levels) =
  Program
    (List.map
       (function
         | Function f ->
             let dot =
               match dump_prefix with
               | Some prefix when !Settings.debug ->
                   Some
                     (Filename.chop_extension prefix ^ "." ^ f.name
                    ^ ".regalloc.dot")
               | _ -> None
             in
             Function
               { f with instructions = allocate_function ?dot f.instructions }
         | StaticVariable _ as sv -> sv)
       top_levels)