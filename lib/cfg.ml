(* Control-flow analysis: basic blocks, dominators, natural loops.
   See cfg.mli for the contract. The dominator computation is the iterative
   "intersect with two fingers" algorithm from Cooper, Harvey & Kennedy,
   "A Simple, Fast Dominance Algorithm" (2001): process blocks in reverse
   postorder, meet predecessors by walking idom chains toward the entry. *)

open Tacky
module IntSet = Set.Make (Int)

type block = {
  id : int;
  label : string option;
  start : int;
  len : int;
  succs : int list;
  preds : int list;
}

type loop = {
  header : int;
  blocks : int list;
  back_edges : (int * int) list;
  parent : int option;
  children : int list;
  preheader : int option;
}

type t = {
  instrs : instruction array;
  blocks : block array;
  entry : int;
  idom : int array;
  dom_children : int list array;
  rpo : int list;
  back_edges : (int * int) list;
  loops : loop array;
  loop_of : int option array;
  depth : int array;
}

let is_terminator = function
  | Jump _ | JumpIfZero _ | JumpIfNotZero _ | Return _ -> true
  | _ -> false

let empty =
  {
    instrs = [||];
    blocks = [||];
    entry = 0;
    idom = [||];
    dom_children = [||];
    rpo = [];
    back_edges = [];
    loops = [||];
    loop_of = [||];
    depth = [||];
  }

(* ---- basic blocks ---- *)

(* Split the body into maximal runs: a new block opens at every Label and
   after every terminator. Block 0 is the entry whether or not it has a
   label. Edges mirror the dataflow passes: Jump targets its label,
   JumpIf targets the label and falls through, Return exits. *)
let split_blocks instrs =
  let n = Array.length instrs in
  let starts = ref [] in
  let cur = ref 0 in
  for i = 1 to n - 1 do
    if (match instrs.(i) with Label _ -> true | _ -> false)
       || is_terminator instrs.(i - 1)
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
  let label_id = Hashtbl.create 16 in
  let blocks =
    Array.of_list
      (List.mapi
         (fun id (start, len) ->
           let label =
             match instrs.(start) with Label l -> Some l | _ -> None
           in
           Option.iter (fun l -> Hashtbl.replace label_id l id) label;
           { id; label; start; len; succs = []; preds = [] })
         ranges)
  in
  let target l =
    match Hashtbl.find_opt label_id l with Some j -> [ j ] | None -> []
  in
  let fallthrough id = if id + 1 < nb then [ id + 1 ] else [] in
  let succs_of id =
    let last = instrs.(blocks.(id).start + blocks.(id).len - 1) in
    let raw =
      match last with
      | Jump l -> target l
      | JumpIfZero (_, l) | JumpIfNotZero (_, l) -> target l @ fallthrough id
      | Return _ -> []
      | _ -> fallthrough id
    in
    (* dedupe, keeping order: a branch to the fallthrough label is one edge *)
    List.fold_left
      (fun acc x -> if List.mem x acc then acc else acc @ [ x ])
      [] raw
  in
  Array.iteri (fun id b -> blocks.(id) <- { b with succs = succs_of id }) blocks;
  let preds = Array.make nb [] in
  Array.iter
    (fun b -> List.iter (fun j -> preds.(j) <- b.id :: preds.(j)) b.succs)
    blocks;
  Array.iteri (fun id b -> blocks.(id) <- { b with preds = preds.(id) }) blocks;
  (blocks, label_id)

(* ---- reverse postorder ---- *)

(* Iterative DFS (explicit stack, no recursion limit on deep CFGs). Each node
   is pushed twice: once to expand, once to record its postorder number. *)
let postorder blocks entry =
  let nb = Array.length blocks in
  let po_num = Array.make nb (-1) in
  let visited = Array.make nb false in
  let counter = ref 0 in
  let order = ref [] in
  let stack = ref [ (entry, false) ] in
  visited.(entry) <- true;
  while !stack <> [] do
    match !stack with
    | [] -> ()
    | (u, expanded) :: rest ->
        stack := rest;
        if expanded then begin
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
            blocks.(u).succs
        end
  done;
  (po_num, !order)

(* ---- dominators (Cooper–Harvey–Kennedy) ---- *)

let dominators blocks entry rpo po_num =
  let nb = Array.length blocks in
  let idom = Array.make nb (-1) in
  idom.(entry) <- entry;
  (* walk both fingers up the partial dom tree until they meet; postorder
     numbers increase toward the entry, so the smaller number climbs. *)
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
        if b <> entry then
          match List.filter (fun p -> idom.(p) <> -1) blocks.(b).preds with
          | [] -> () (* unreachable *)
          | p0 :: rest ->
              let d = List.fold_left intersect p0 rest in
              if idom.(b) <> d then begin
                idom.(b) <- d;
                changed := true
              end)
      rpo
  done;
  idom

(* Dominator-tree preorder intervals give O(1) dominance tests:
   a dominates b iff b's interval nests inside a's. *)
let dom_intervals dom_children entry =
  let nb = Array.length dom_children in
  let tin = Array.make nb (-1) in
  let tout = Array.make nb (-1) in
  let timer = ref 0 in
  let stack = ref [ (entry, false) ] in
  while !stack <> [] do
    match !stack with
    | [] -> ()
    | (u, exit) :: rest ->
        stack := rest;
        if exit then tout.(u) <- !timer
        else begin
          tin.(u) <- !timer;
          incr timer;
          stack := (u, true) :: !stack;
          List.iter (fun c -> stack := (c, false) :: !stack) dom_children.(u)
        end
  done;
  (tin, tout)

(* ---- natural loops ---- *)

(* The natural loop of back edge n -> h is h plus every node that reaches n
   without going through h: walk predecessors from n, stopping at h. Loops
   sharing a header are merged (their union is the loop of that header). *)
let natural_loops blocks back_edges =
  let tbl = Hashtbl.create 8 in
  List.iter
    (fun (n, h) ->
      let body = ref (IntSet.singleton h) in
      let stack = ref [] in
      if n <> h then begin
        body := IntSet.add n !body;
        stack := [ n ]
      end;
      while !stack <> [] do
        match !stack with
        | [] -> ()
        | m :: rest ->
            stack := rest;
            List.iter
              (fun p ->
                if not (IntSet.mem p !body) then begin
                  body := IntSet.add p !body;
                  stack := p :: !stack
                end)
              blocks.(m).preds
      done;
      let prev_body, prev_edges =
        try Hashtbl.find tbl h with Not_found -> (IntSet.empty, [])
      in
      Hashtbl.replace tbl h (IntSet.union prev_body !body, (n, h) :: prev_edges))
    back_edges;
  Hashtbl.fold (fun h (b, e) acc -> (h, b, List.rev e) :: acc) tbl []
  |> List.sort (fun (h1, b1, _) (h2, b2, _) ->
         let c = compare (IntSet.cardinal b2) (IntSet.cardinal b1) in
         if c <> 0 then c else compare h1 h2)

(* Nesting forest: with loops ordered outermost-first, a loop's parent is the
   last (smallest) earlier loop whose body contains its header. *)
let nest blocks raw_loops nb =
  let nl = List.length raw_loops in
  let bodies = Array.of_list (List.map (fun (_, b, _) -> b) raw_loops) in
  let headers = Array.of_list (List.map (fun (h, _, _) -> h) raw_loops) in
  let parent = Array.make nl None in
  for i = 0 to nl - 1 do
    let h = headers.(i) in
    for j = 0 to i - 1 do
      if IntSet.mem h bodies.(j) then parent.(i) <- Some j
    done
  done;
  let children = Array.make nl [] in
  Array.iteri
    (fun i p ->
      match p with
      | Some j -> children.(j) <- i :: children.(j)
      | None -> ())
    parent;
  let loop_depth = Array.make nl 0 in
  let depth = Array.make nb 0 in
  let loop_of = Array.make nb None in
  let loops =
    Array.of_list
      (List.mapi
         (fun i (h, body, edges) ->
           let d =
             match parent.(i) with Some p -> loop_depth.(p) + 1 | None -> 1
           in
           loop_depth.(i) <- d;
           IntSet.iter
             (fun b ->
               depth.(b) <- d;
               loop_of.(b) <- Some i)
             body;
           let preheader =
             match
               List.filter
                 (fun p -> not (IntSet.mem p body))
                 blocks.(h).preds
             with
             | [ p ] when blocks.(p).succs = [ h ] -> Some p
             | _ -> None
           in
           {
             header = h;
             blocks = IntSet.elements body;
             back_edges = edges;
             parent = parent.(i);
             children = List.sort compare children.(i);
             preheader;
           })
         raw_loops)
  in
  (loops, loop_of, depth)

(* ---- build ---- *)

let build body =
  let instrs = Array.of_list body in
  let n = Array.length instrs in
  if n = 0 then empty
  else
    let blocks, _label_id = split_blocks instrs in
    let nb = Array.length blocks in
    let entry = 0 in
    let po_num, po = postorder blocks entry in
    let rpo = List.rev po in
    let idom = dominators blocks entry rpo po_num in
    let dom_children = Array.make nb [] in
    Array.iteri
      (fun b d ->
        if d <> -1 && b <> entry then
          dom_children.(d) <- b :: dom_children.(d))
      idom;
    Array.iteri
      (fun i cs -> dom_children.(i) <- List.sort compare cs)
      dom_children;
    let tin, tout = dom_intervals dom_children entry in
    let dominates a b =
      a >= 0 && a < nb && b >= 0 && b < nb
      && tin.(a) <> -1 && tin.(b) <> -1
      && tin.(a) <= tin.(b) && tout.(b) <= tout.(a)
    in
    let back_edges = ref [] in
    for u = 0 to nb - 1 do
      if tin.(u) <> -1 then
        List.iter
          (fun v -> if dominates v u then back_edges := (u, v) :: !back_edges)
          blocks.(u).succs
    done;
    let back_edges = List.rev !back_edges in
    let raw_loops = natural_loops blocks back_edges in
    let loops, loop_of, depth = nest blocks raw_loops nb in
    {
      instrs;
      blocks;
      entry;
      idom;
      dom_children;
      rpo;
      back_edges;
      loops;
      loop_of;
      depth;
    }

let dominates t a b =
  let nb = Array.length t.blocks in
  if a < 0 || a >= nb || b < 0 || b >= nb then false
  else
    (* recompute intervals lazily would cost; instead walk the idom chain.
       For the sizes here a chain walk is fine and keeps t free of extra
       interval fields. *)
    let rec up x =
      if x = a then true
      else if x = t.entry || t.idom.(x) = -1 || t.idom.(x) = x then false
      else up t.idom.(x)
    in
    t.idom.(b) <> -1 && up b

(* Dominance frontier of each block: DF(n) is the set of blocks m such that n
   dominates some predecessor of m but does not strictly dominate m. This is
   exactly where phi nodes must be placed for a definition in n. Standard
   bottom-up walk over the dominator tree. *)
let dominance_frontiers t =
  let nb = Array.length t.blocks in
  let df = Array.make nb [] in
  let add n b = if not (List.mem b df.(n)) then df.(n) <- b :: df.(n) in
  for b = 0 to nb - 1 do
    if t.idom.(b) <> -1 then
      match t.blocks.(b).preds with
      | _ :: _ :: _ as preds ->
          List.iter
            (fun p ->
              let runner = ref p in
              while !runner <> t.idom.(b) && !runner <> -1 do
                add !runner b;
                runner := t.idom.(!runner)
              done)
            preds
      | _ -> ()
  done;
  Array.map (List.sort compare) df

let block_of_label t l =
  Array.find_opt (fun b -> b.label = Some l) t.blocks
  |> Option.map (fun b -> b.id)

let instrs_of_block t b =
  Array.sub t.instrs b.start b.len |> Array.to_list

(* ---- dump ---- *)

let show_ids ids = "[" ^ String.concat "," (List.map (Printf.sprintf "b%d") ids) ^ "]"

let show_edges edges =
  String.concat ", " (List.map (fun (a, b) -> Printf.sprintf "b%d->b%d" a b) edges)

let dump t =
  let buf = Buffer.create 256 in
  let nb = Array.length t.blocks in
  Printf.bprintf buf "cfg: %d blocks, entry b%d\n" nb t.entry;
  Array.iter
    (fun b ->
      let label = match b.label with Some l -> l ^ ":" | None -> "-" in
      let idom =
        if t.idom.(b.id) = -1 then "unreachable"
        else Printf.sprintf "b%d" t.idom.(b.id)
      in
      Printf.bprintf buf
        "b%d %s start=%d len=%d succs=%s preds=%s idom=%s depth=%d\n" b.id
        label b.start b.len (show_ids b.succs) (show_ids b.preds) idom
        t.depth.(b.id))
    t.blocks;
  if t.back_edges <> [] then
    Printf.bprintf buf "back-edges: %s\n" (show_edges t.back_edges);
  if Array.length t.loops > 0 then begin
    Buffer.add_string buf "loops (outermost first):\n";
    Array.iteri
      (fun i l ->
        let parent =
          match l.parent with Some p -> Printf.sprintf "loop%d" p | None -> "-"
        in
        let preheader =
          match l.preheader with
          | Some p -> Printf.sprintf "b%d" p
          | None -> "-"
        in
        Printf.bprintf buf
          "  loop%d header=b%d blocks=%s parent=%s preheader=%s back-edges=%s\n"
          i l.header (show_ids l.blocks) parent preheader
          (show_edges l.back_edges))
      t.loops
  end;
  Buffer.contents buf
