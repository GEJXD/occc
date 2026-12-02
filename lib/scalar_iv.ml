open Tacky

type induction = { initial : tacky_val; step : Int64.t }

let defined_var = function
  | Unary { dst = Var v; _ } | Binary { dst = Var v; _ }
  | Copy { dst = Var v; _ } | SignExtend { dst = Var v; _ }
  | ZeroExtend { dst = Var v; _ } | Truncate { dst = Var v; _ }
  | AddrOf { dst = Var v; _ } | Load { dst = Var v; _ }
  | AddPtr { dst = Var v; _ } | FunCall { dst = Var v; _ }
  | Phi { dst = Var v; _ } -> Some v
  | _ -> None

let constant t bits = Constant (Types.normalize t bits, t)

let normalize_constant t = function
  | Constant (bits, _) -> constant t bits
  | Var _ as v -> v

let cheap_scale t = function
  | Constant (bits, _) ->
      bits = 0L || bits = Types.normalize t (-1L)
      || (bits > 0L && Int64.logand bits (Int64.sub bits 1L) = 0L)
  | Var _ -> false

let optimize (ctx : Context.t) body =
  let cfg = Cfg.build body in
  if Array.length cfg.loops = 0 then body
  else
    let instrs = cfg.instrs in
    let size = Array.length instrs in
    let type_of = type_of_val ctx.symbols in
    let same_width t other =
      Types.is_integer other && Types.size ctx.types t = Types.size ctx.types other
    in
    let local_integer v =
      match Symbols.get_opt ctx.symbols v with
      | Some { attrs = Symbols.LocalAttr; t } ->
          Types.is_integer t && not (Symbols.is_address_taken ctx.symbols v)
      | _ -> false
    in
    let blocks = Array.make size 0 in
    let defs = Hashtbl.create 32 in
    Array.iter
      (fun (b : Cfg.block) ->
        for i = b.start to b.start + b.len - 1 do
          blocks.(i) <- b.id;
          match defined_var instrs.(i) with
          | Some v when local_integer v -> Hashtbl.add defs v i
          | _ -> ()
        done)
      cfg.blocks;
    let available_before block index = function
      | Constant (_, t) -> Types.is_integer t
      | Var v -> (
          match Hashtbl.find_opt defs v with
          | Some d ->
              let defining_block = blocks.(d) in
              if defining_block = block then d < index
              else Cfg.dominates cfg defining_block block
          | None -> false)
    in
    (* Chase copies only through available SSA definitions. A copy from mutable
       memory or an incoming parameter is itself a stable snapshot. *)
    let rec copy_root = function
      | Var v as value -> (
          let d = Hashtbl.find defs v in
          match instrs.(d) with
          | Copy { src; dst }
            when available_before blocks.(d) d src
                 && same_width (type_of dst) (type_of src) ->
              copy_root src
          | _ -> value)
      | Constant _ as value -> value
    in
    let resolve block index value =
      if available_before block index value then Some (copy_root value) else None
    in
    let rec constant_bits = function
      | Constant (bits, _) -> Some bits
      | Var v -> (
          let d = Hashtbl.find defs v in
          match instrs.(d) with
          | Unary { op = Negate; src; dst } when same_width (type_of dst) (type_of src) ->
              Option.bind (resolve blocks.(d) d src) (fun root ->
                  Option.map Int64.neg (constant_bits root))
          | _ -> None)
    in
    let edge_position (b : Cfg.block) =
      let next = b.start + b.len in
      match instrs.(next - 1) with
      | Jump _ | JumpIfZero _ | JumpIfNotZero _ | Return _ -> next - 1
      | _ -> next
    in
    let insertions = Array.make (size + 1) [] in
    let insert index instr = insertions.(index) <- instr :: insertions.(index) in
    let fresh t =
      let name = Unique_ids.make_temporary ctx.ids in
      Symbols.add_automatic_var ctx.symbols name ~t;
      Var name
    in
    let emit index t make_instruction =
      let dst = fresh t in
      insert index (make_instruction dst);
      dst
    in
    let retype index t src =
      if type_of src = t then src
      else emit index t (fun dst -> Copy { src; dst })
    in
    (* Multiplication wraps at the destination width for signed and unsigned
       TACKY alike. Share any retyping of the scale across both products. *)
    let multiply_by index t scale =
      let typed_scale = lazy (retype index t scale) in
      fun factor ->
        match (normalize_constant t factor, scale) with
        | Constant (a, _), Constant (b, _) -> constant t (Int64.mul a b)
        | Constant (0L, _), _ -> constant t 0L
        | Constant (1L, _), _ -> Lazy.force typed_scale
        | Constant (bits, _), _ when bits = Types.normalize t (-1L) ->
            let src = Lazy.force typed_scale in
            emit index t (fun dst -> Unary { op = Negate; src; dst })
        | factor, _ ->
            let src1 = retype index t factor in
            let src2 = Lazy.force typed_scale in
            emit index t (fun dst -> Binary { op = Multiply; src1; src2; dst })
    in
    let changed = ref false in
    (* Reuse one membership array across loops and visit inner loops first. *)
    let membership = Array.make (Array.length cfg.blocks) (-1) in
    let reduce_loop loop_index (loop : Cfg.loop) =
      match (loop.preheader, loop.back_edges) with
      | Some pre, [ (latch, _) ] ->
          let header = cfg.blocks.(loop.header) in
          let preblock = cfg.blocks.(pre) and latchblock = cfg.blocks.(latch) in
          (match (header.label, preblock.label, latchblock.label) with
          | Some _, Some pre_label, Some latch_label
            when List.length header.preds = 2 && Cfg.dominates cfg pre header.id ->
              let entry_pos = edge_position preblock in
              let latch_pos = edge_position latchblock in
              let step_of iv t update =
                match resolve latch latch_pos update with
                | Some (Var v) -> (
                    let d = Hashtbl.find defs v in
                    let block = blocks.(d) in
                    let offset base offset =
                      if resolve block d base = Some iv then
                        Option.bind (resolve block d offset) constant_bits
                      else None
                    in
                    match instrs.(d) with
                    | Binary { op = ((Add | Subtract) as op); src1; src2; dst }
                      when Cfg.dominates cfg header.id block
                           && same_width t (type_of dst)
                           && same_width t (type_of src1) && same_width t (type_of src2) ->
                        (match (op, offset src1 src2) with
                        | Add, None -> offset src2 src1
                        | Subtract, step -> Option.map Int64.neg step
                        | _, step -> step)
                    | _ -> None)
                | _ -> None
              in
              let inductions = Hashtbl.create 4 in
              for i = header.start + 1 to header.start + header.len - 1 do
                match instrs.(i) with
                | Phi { dst = (Var name as iv); sources = ([ _; _ ] as sources) }
                  when Hashtbl.mem defs name ->
                    let t = type_of iv in
                    (match (List.assoc_opt pre_label sources, List.assoc_opt latch_label sources) with
                    | Some initial, Some update
                      when same_width t (type_of initial) && same_width t (type_of update) ->
                        (match (resolve pre entry_pos initial, step_of iv t update) with
                        | Some initial, Some step -> Hashtbl.add inductions name { initial; step }
                        | _ -> ())
                    | _ -> ())
                | _ -> ()
              done;
              if Hashtbl.length inductions > 0 then begin
                List.iter (fun b -> membership.(b) <- loop_index) loop.blocks;
                let derived = Hashtbl.create 4 in
                let invariant = function
                  | Constant _ -> true
                  | Var v as value ->
                      membership.(blocks.(Hashtbl.find defs v)) <> loop_index
                      && available_before pre entry_pos value
                in
                let recurrence t name { initial; step } scale =
                  let key = (name, scale, t) in
                  match Hashtbl.find_opt derived key with
                  | Some value -> value
                  | None ->
                      let product = multiply_by entry_pos t scale in
                      let init = product initial in
                      let delta = product (constant t step) in
                      let value =
                        match delta with
                        | Constant (0L, _) -> init
                        | _ ->
                            let value = fresh t in
                            let update = fresh t in
                            insert (header.start + 1)
                              (Phi { dst = value; sources = [ (pre_label, init); (latch_label, update) ] });
                            (* Compute the next value at the end of the latch,
                               before the back edge can consume it. *)
                            insert latch_pos
                              (Binary { op = Add; src1 = value; src2 = delta; dst = update });
                            value
                      in
                      Hashtbl.add derived key value;
                      value
                in
                let replace_multiply block index t src1 src2 dst =
                  match (resolve block index src1, resolve block index src2) with
                  | Some a, Some b ->
                      let candidate iv scale =
                        match iv with
                        | Var name -> (
                            match Hashtbl.find_opt inductions name with
                            | Some induction when invariant scale ->
                                let scale = normalize_constant t scale in
                                if cheap_scale t scale then None
                                else Some (recurrence t name induction scale)
                            | _ -> None)
                        | _ -> None
                      in
                      let result =
                        match candidate a b with Some _ as r -> r | None -> candidate b a
                      in
                      (match result with
                      | Some src ->
                          instrs.(index) <- Copy { src; dst };
                          changed := true
                      | None -> ())
                  | _ -> ()
                in
                List.iter
                  (fun b ->
                    if Cfg.dominates cfg header.id b then begin
                      let block = cfg.blocks.(b) in
                      for i = block.start to block.start + block.len - 1 do
                        match instrs.(i) with
                        | Binary { op = Multiply; src1; src2; dst = (Var name as dst) }
                          when Hashtbl.mem defs name ->
                            let t = type_of dst in
                            if type_of src1 = t && type_of src2 = t then
                              replace_multiply b i t src1 src2 dst
                        | _ -> ()
                      done
                    end)
                  loop.blocks
              end
          | _ -> ())
      | _ -> ()
    in
    for i = Array.length cfg.loops - 1 downto 0 do
      reduce_loop i cfg.loops.(i)
    done;
    if not !changed then body
    else
      let result = ref [] in
      for i = size downto 0 do
        if i < size then result := instrs.(i) :: !result;
        result := List.rev_append insertions.(i) !result
      done;
      !result
