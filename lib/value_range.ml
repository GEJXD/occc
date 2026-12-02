open Tacky
module Env = Map.Make (String)

type interval = { lo : int64; hi : int64 }

type integer = {
  ty : Types.t;
  width : int;
  signed : bool;
  full : interval;
}

let singleton v = { lo = v; hi = v }
let boolean = { lo = 0L; hi = 1L }
let compare kind = if kind.signed then Int64.compare else Int64.unsigned_compare
let min kind a b = if compare kind a b <= 0 then a else b
let max kind a b = if compare kind a b >= 0 then a else b
let hull kind a b = { lo = min kind a.lo b.lo; hi = max kind a.hi b.hi }

let same_representation a b = a.width = b.width && a.signed = b.signed

let integer_type (ctx : Context.t) ty =
  let width = 8 * Types.size ctx.types ty in
  let signed = Types.is_signed ty in
  let full =
    if signed then
      let lo = Int64.shift_left (-1L) (width - 1) in
      { lo; hi = Int64.lognot lo }
    else { lo = 0L; hi = Int64.shift_right_logical (-1L) (64 - width) }
  in
  { ty; width; signed; full }

let cast src dst r =
  if same_representation src dst then r
  else if r.lo = r.hi then singleton (Types.normalize dst.ty r.lo)
  else if src.signed && dst.signed then
    if r.lo >= dst.full.lo && r.hi <= dst.full.hi then r else dst.full
  else if (not src.signed || r.lo >= 0L) && Int64.unsigned_compare r.hi dst.full.hi <= 0
  then r
  else dst.full

(* Check both the host-width operation and normalization to the C type.
   If any endpoint can wrap, use the whole type range. *)
let fits kind n = Types.normalize kind.ty n = n

let checked_add kind a b =
  let n = Int64.add a b in
  let wraps =
    if kind.signed then (b > 0L && n < a) || (b < 0L && n > a)
    else Int64.unsigned_compare n a < 0
  in
  if wraps || not (fits kind n) then None else Some n

let checked_sub kind a b =
  let n = Int64.sub a b in
  let wraps =
    if kind.signed then (b > 0L && n > a) || (b < 0L && n < a)
    else Int64.unsigned_compare a b < 0
  in
  if wraps || not (fits kind n) then None else Some n

let checked_mul kind a b =
  if b = 0L then Some 0L
  else
    let n = Int64.mul a b in
    let wraps =
      if kind.signed then
        (n = Int64.min_int && b = -1L) || Int64.div n b <> a
      else Int64.unsigned_div n b <> a
    in
    if wraps || not (fits kind n) then None else Some n

let checked_interval kind lo hi =
  match (lo, hi) with Some lo, Some hi -> { lo; hi } | _ -> kind.full

let arithmetic kind op a b =
  let nonnegative r = compare kind r.lo 0L >= 0 in
  match op with
  | Add -> checked_interval kind (checked_add kind a.lo b.lo) (checked_add kind a.hi b.hi)
  | Subtract ->
      checked_interval kind (checked_sub kind a.lo b.hi) (checked_sub kind a.hi b.lo)
  | Multiply -> (
      match
        ( checked_mul kind a.lo b.lo, checked_mul kind a.lo b.hi,
          checked_mul kind a.hi b.lo, checked_mul kind a.hi b.hi )
      with
      | Some ll, Some lh, Some hl, Some hh ->
          hull kind (hull kind (singleton ll) (singleton lh))
            (hull kind (singleton hl) (singleton hh))
      | _ -> kind.full)
  | Divide when b.lo = b.hi && compare kind b.lo 0L > 0 ->
      let div = if kind.signed then Int64.div else Int64.unsigned_div in
      { lo = div a.lo b.lo; hi = div a.hi b.lo }
  | Mod when compare kind b.lo 0L > 0 ->
      let limit = Int64.pred b.hi in
      {
        lo = (if nonnegative a then 0L else max kind a.lo (Int64.neg limit));
        hi = max kind 0L (min kind a.hi limit);
      }
  | BitAnd when a.lo = a.hi && b.lo = b.hi -> singleton (Int64.logand a.lo b.lo)
  | BitAnd when nonnegative a && nonnegative b -> { lo = 0L; hi = min kind a.hi b.hi }
  | BitAnd when nonnegative a -> { lo = 0L; hi = a.hi }
  | BitAnd when nonnegative b -> { lo = 0L; hi = b.hi }
  | ShiftRight when b.lo = b.hi && b.lo >= 0L && b.lo < Int64.of_int kind.width ->
      let shift = if kind.signed then Int64.shift_right else Int64.shift_right_logical in
      let count = Int64.to_int b.lo in
      { lo = shift a.lo count; hi = shift a.hi count }
  | _ -> kind.full

let contains kind r x = compare kind r.lo x <= 0 && compare kind x r.hi <= 0

let exclude r x =
  if r.lo = x then
    if r.hi = x then None else Some { r with lo = Int64.succ x }
  else if r.hi = x then Some { r with hi = Int64.pred x }
  else Some r

let truth_value b = singleton (if b then 1L else 0L)

(* Orient ordered comparisons so the same tests serve both directions. *)
let orient op a b =
  match op with
  | GreaterThan -> (LessThan, b, a)
  | GreaterOrEqual -> (LessOrEqual, b, a)
  | _ -> (op, a, b)

let compare_ranges kind op a b =
  let op, a, b = orient op a b in
  let cmp = compare kind in
  match op with
  | LessThan when cmp a.hi b.lo < 0 -> truth_value true
  | LessThan when cmp a.lo b.hi >= 0 -> truth_value false
  | LessOrEqual when cmp a.hi b.lo <= 0 -> truth_value true
  | LessOrEqual when cmp a.lo b.hi > 0 -> truth_value false
  | Equal | NotEqual ->
      if cmp a.hi b.lo < 0 || cmp b.hi a.lo < 0 then truth_value (op = NotEqual)
      else if a.lo = a.hi && a.lo = b.lo && b.lo = b.hi then truth_value (op = Equal)
      else boolean
  | _ -> boolean

let restrict_comparison kind op a b =
  let restrict op a b =
    let cmp = compare kind in
    match op with
    | LessThan when cmp a.lo b.hi < 0 ->
        Some
          ( { a with hi = min kind a.hi (Int64.pred b.hi) },
            { b with lo = max kind b.lo (Int64.succ a.lo) } )
    | LessOrEqual when cmp a.lo b.hi <= 0 ->
        Some ({ a with hi = min kind a.hi b.hi }, { b with lo = max kind b.lo a.lo })
    | Equal ->
        let lo = max kind a.lo b.lo and hi = min kind a.hi b.hi in
        if cmp lo hi > 0 then None else Some ({ lo; hi }, { lo; hi })
    | NotEqual when a.lo = a.hi -> Option.map (fun b -> (a, b)) (exclude b a.lo)
    | NotEqual when b.lo = b.hi -> Option.map (fun a -> (a, b)) (exclude a b.lo)
    | NotEqual -> Some (a, b)
    | _ -> None
  in
  let oriented, a, b = orient op a b in
  let result = restrict oriented a b in
  if oriented = op then result else Option.map (fun (a, b) -> (b, a)) result

let is_comparison = function
  | Equal | NotEqual | LessThan | LessOrEqual | GreaterThan | GreaterOrEqual -> true
  | _ -> false

let negate_comparison = function
  | LessThan -> GreaterOrEqual
  | LessOrEqual -> GreaterThan
  | GreaterThan -> LessOrEqual
  | GreaterOrEqual -> LessThan
  | Equal -> NotEqual
  | NotEqual -> Equal
  | op -> op

let is_power_of_two v = v > 0L && Int64.logand v (Int64.pred v) = 0L

let rec log2 v = if v = 1L then 0 else 1 + log2 (Int64.shift_right_logical v 1)

(* An absent fact stands for the whole type. An absent edge state stands
   for an edge that cannot execute under the facts seen so far. *)
type edge = {
  target : int;
  truth : bool option;
  widen : bool;
  mutable state : (integer * interval) Env.t option;
}

let merge ~widen previous incoming =
  if previous == incoming then previous
  else
    Env.merge
      (fun _ a b ->
        match (a, b) with
        | Some (kind, a), Some (_, b) ->
            let merged =
              if widen then
                {
                  lo = (if compare kind b.lo a.lo < 0 then kind.full.lo else a.lo);
                  hi = (if compare kind b.hi a.hi > 0 then kind.full.hi else a.hi);
                }
              else hull kind a b
            in
            if merged = kind.full then None else Some (kind, merged)
        | _ -> None)
      previous incoming

let optimize (ctx : Context.t) body =
  if body = [] then body
  else
    let cfg = Cfg.build body in
    let instrs = cfg.instrs in
    let count = Array.length cfg.blocks in
    let domains = Hashtbl.create 8 in
    let domain ty =
      if not (Types.is_integer ty) then None
      else
        match Hashtbl.find_opt domains ty with
        | Some _ as found -> found
        | None ->
            let kind = integer_type ctx ty in
            Hashtbl.add domains ty kind;
            Some kind
    in
    let variables = Hashtbl.create 32 in
    let variable name =
      match Hashtbl.find_opt variables name with
      | Some found -> found
      | None ->
          let found =
            Option.map
              (fun kind -> (kind, not (Tacky_opt.is_mutable_var ctx name)))
              (domain (Symbols.get ctx.symbols name).t)
          in
          Hashtbl.add variables name found;
          found
    in
    let read env = function
      | Constant (v, ty) -> Option.map (fun kind -> (kind, singleton (Types.normalize ty v))) (domain ty)
      | Var name -> (
          match Env.find_opt name env with
          | Some _ as fact -> fact
          | None -> Option.map (fun (kind, _) -> (kind, kind.full)) (variable name))
    in
    let bind env dst r =
      match dst with
      | Constant _ -> env
      | Var name -> (
          match variable name with
          | Some (kind, true) -> (
              match r with
              | Some r when r <> kind.full -> Env.add name (kind, r) env
              | _ -> Env.remove name env)
          | _ -> env)
    in
    let stable = function
      | Constant _ -> true
      | Var name -> (
          match variable name with Some (_, stable) -> stable | None -> false)
    in
    let binary env op src1 src2 =
      match (read env src1, read env src2) with
      | Some (kind, a), Some (other, b)
        when op = ShiftRight || same_representation kind other ->
          if is_comparison op then
            Some (compare_ranges kind op a b)
          else Some (arithmetic kind op a b)
      | _ -> if is_comparison op then Some boolean else None
    in
    let transfer env = function
      | Copy { src; dst } | SignExtend { src; dst } | ZeroExtend { src; dst }
      | Truncate { src; dst } ->
          let r =
            match (read env src, domain (type_of_val ctx.symbols dst)) with
            | Some (src, r), Some dst -> Some (cast src dst r)
            | _ -> None
          in
          bind env dst r
      | Unary { op; src; dst } ->
          let r =
            match (op, read env src) with
            | Not, Some (kind, r) ->
                Some
                  (if not (contains kind r 0L) then truth_value false
                   else if r.lo = r.hi then truth_value true
                   else boolean)
            | Not, None -> Some boolean
            | Complement, Some (kind, r) ->
                Some
                  { lo = Types.normalize kind.ty (Int64.lognot r.hi);
                    hi = Types.normalize kind.ty (Int64.lognot r.lo) }
            | Negate, Some (kind, r) ->
                Some (checked_interval kind (checked_sub kind 0L r.hi) (checked_sub kind 0L r.lo))
            | (Complement | Negate), None -> None
          in
          bind env dst r
      | Binary { op; src1; src2; dst } -> bind env dst (binary env op src1 src2)
      | AddrOf { dst; _ } | Load { dst; _ } | AddPtr { dst; _ } | FunCall { dst; _ } ->
          bind env dst None
      | _ -> env
    in
    let predicates = Hashtbl.create 16 in
    List.iter
      (fun id ->
        let block = cfg.blocks.(id) in
        for i = block.start to block.start + block.len - 1 do
          match instrs.(i) with
          | Binary { op; src1; src2; dst = Var name }
            when is_comparison op && stable (Var name) && stable src1 && stable src2 ->
              Hashtbl.replace predicates name (op, src1, src2)
          | _ -> ()
        done)
      cfg.rpo;
    let restrict_branch env cond truth =
      match read env cond with
      | None -> Some env
      | Some (kind, r) ->
          let narrowed =
            if truth then exclude r 0L
            else if contains kind r 0L then Some (singleton 0L)
            else None
          in
          Option.bind narrowed (fun r ->
              let env = bind env cond (Some r) in
              match cond with
              | Var name -> (
                  match Hashtbl.find_opt predicates name with
                  | Some (op, src1, src2) -> (
                      match (read env src1, read env src2) with
                      | Some (kind, a), Some (other, b) when same_representation kind other ->
                          let op = if truth then op else negate_comparison op in
                          Option.map
                            (fun (a, b) -> bind (bind env src1 (Some a)) src2 (Some b))
                            (restrict_comparison kind op a b)
                      | _ -> Some env)
                  | None -> Some env)
              | _ -> Some env)
    in
    let incoming = Array.make count [] in
    let order = Array.make count (-1) in
    List.iteri (fun i b -> order.(b) <- i) cfg.rpo;
    let outgoing =
      Array.map
        (fun (block : Cfg.block) ->
          let branch =
            match instrs.(block.start + block.len - 1) with
            | JumpIfZero (v, label) -> Some (v, label, false)
            | JumpIfNotZero (v, label) -> Some (v, label, true)
            | _ -> None
          in
          let edges =
            List.map
              (fun target ->
                let truth =
                  match branch with
                  | Some (_, label, taken) ->
                      let is_target = cfg.blocks.(target).label = Some label in
                      let falls_through = target = block.id + 1 in
                      if is_target && falls_through then None
                      else Some (if is_target then taken else not taken)
                  | None -> None
                in
                (* Every cycle crosses a non-forward RPO edge, even when
                   the cycle has no single dominating header. *)
                let widen = order.(target) <= order.(block.id) in
                let edge = { target; truth; widen; state = None } in
                incoming.(target) <- (block.label, edge) :: incoming.(target);
                edge)
              block.succs
          in
          (Option.map (fun (v, _, _) -> v) branch, edges))
        cfg.blocks
    in
    let phis =
      Array.map
        (fun (block : Cfg.block) ->
          let rec collect i acc =
            if i = block.start + block.len then (i, acc)
            else
              match instrs.(i) with
              | Label _ -> collect (i + 1) acc
              | Phi { dst = Var name; sources } ->
                  let acc =
                    match variable name with
                    | Some (kind, true) ->
                        let sources =
                          List.map
                            (fun (label, value) ->
                              (List.assoc (Some label) incoming.(block.id), value))
                            sources
                        in
                        (Var name, kind, sources) :: acc
                    | _ -> acc
                  in
                  collect (i + 1) acc
              | _ -> (i, acc)
          in
          collect block.start [])
        cfg.blocks
    in
    let begin_block id =
      let input =
        if id = cfg.entry then Some Env.empty
        else
          List.fold_left
            (fun input (_, edge) ->
              match (input, edge.state) with
              | _, None -> input
              | None, state -> state
              | Some a, Some b -> Some (merge ~widen:false a b))
            None incoming.(id)
      in
      Option.map
        (fun env ->
          List.fold_left
            (fun env (dst, kind, sources) ->
              (* Each phi reads its corresponding predecessor state. Even
                 when an edge is a self-loop, these are parallel reads. *)
              let r =
                List.fold_left
                  (fun r (edge, value) ->
                    match edge.state with
                    | None -> r
                    | Some incoming ->
                        let v =
                          match read incoming value with
                          | Some (src, v) -> cast src kind v
                          | None -> kind.full
                        in
                        Some (match r with None -> v | Some r -> hull kind r v))
                  None sources
              in
              bind env dst r)
            env (snd phis.(id)))
        input
    in
    let queue = Queue.create () in
    let queued = Array.make count false in
    let enqueue id =
      if not queued.(id) then begin
        queued.(id) <- true;
        Queue.push id queue
      end
    in
    let update_edge edge env =
      match edge.state with
      | None ->
          edge.state <- Some env;
          enqueue edge.target
      | Some old ->
          let joined = merge ~widen:edge.widen old env in
          if old != joined && not (Env.equal ( = ) old joined) then begin
            edge.state <- Some joined;
            enqueue edge.target
          end
    in
    enqueue cfg.entry;
    while not (Queue.is_empty queue) do
      let id = Queue.pop queue in
      queued.(id) <- false;
      match begin_block id with
      | None -> ()
      | Some input ->
          let block = cfg.blocks.(id) in
          let env = ref input in
          for i = fst phis.(id) to block.start + block.len - 1 do
            env := transfer !env instrs.(i)
          done;
          let branch, edges = outgoing.(id) in
          List.iter
            (fun edge ->
              let refined =
                match (branch, edge.truth) with
                | Some cond, Some truth -> restrict_branch !env cond truth
                | _ -> Some !env
              in
              Option.iter (update_edge edge) refined)
            edges
    done;
    let rewrite env instr =
      match instr with
      | Binary { op = ((Divide | Mod) as op); src1; src2; dst } -> (
          match (read env src1, read env src2) with
          | Some (kind, a), Some (other, b)
            when kind.signed && a.lo >= 0L && same_representation kind other
                 && b.lo = b.hi && is_power_of_two b.lo ->
              let op, src2 =
                if op = Mod then (BitAnd, Constant (Int64.pred b.lo, kind.ty))
                else (ShiftRight, Constant (Int64.of_int (log2 b.lo), Types.Int))
              in
              Binary { op; src1; src2; dst }
          | _ -> instr)
      | Binary { op; src1; src2; dst } when is_comparison op -> (
          match binary env op src1 src2 with
          | Some r when r.lo = r.hi ->
              Copy { src = Constant (r.lo, type_of_val ctx.symbols dst); dst }
          | _ -> instr)
      | _ -> instr
    in
    (* Replay with the final incoming facts. Keeping terminators and phis
       intact lets CFG cleanup remove infeasible edges together with their
       phi inputs. *)
    let changed = ref false in
    List.iter
      (fun id ->
        match begin_block id with
        | None -> ()
        | Some input ->
            let block = cfg.blocks.(id) in
            let env = ref input in
            for i = fst phis.(id) to block.start + block.len - 1 do
              let instr = instrs.(i) in
              let rewritten = rewrite !env instr in
              if rewritten != instr then begin
                instrs.(i) <- rewritten;
                changed := true
              end;
              env := transfer !env instr
            done)
      cfg.rpo;
    if !changed then Array.to_list instrs else body
