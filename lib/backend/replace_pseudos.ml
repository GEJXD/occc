open Assembly

(* map mothods: add lookup find note that functional data structure are
   persistent. *)
module StringMap = Map.Make (String)

(* a state variant to represent the current state, for more functional, I prefer
   do not use ref keywords *)
type replacement_state = {
  current_offset : int; (* last used stack cell *)
  offset_map : int StringMap.t (* a map from int to string(pseudoregister) *);
}

let replace_operand (ctx : Context.t) state = function
  (* if it's a pseudoregister, replace it with a stack slot *)
  | Pseudo s -> (
      if Symbols.is_static ctx.symbols s then (state, Data s)
      else
        match StringMap.find_opt s state.offset_map with
        (* We've already assigned this operand a stack slot *)
        | Some offset -> (state, Stack offset)
        (* We haven't already assigned this operand a stack slot;
         * assign it and update state. Slots are sized and aligned to the
         * variable's type. *)
        | None ->
            let t = (Symbols.get ctx.symbols s).t in
            let size = Types.size ctx.types t in
            let align = Types.alignment ctx.types t in
            let new_offset =
              Rounding.round_away_from_zero align (state.current_offset - size)
            in
            let new_state =
              {
                current_offset = new_offset;
                offset_map = StringMap.add s new_offset state.offset_map;
              }
            in
            (new_state, Stack new_offset))
  (* not a pseudo, so nothing to do *)
  | other -> (state, other)

let replace_pseudo_in_instruction (ctx : Context.t) state = function
  | Mov (size, src, dst) ->
      let state1, new_src = replace_operand ctx state src in
      let state2, new_dst = replace_operand ctx state1 dst in
      (state2, Mov (size, new_src, new_dst))
  | Unary (op, size, dst) ->
      let state1, new_dst = replace_operand ctx state dst in
      (state1, Unary (op, size, new_dst))
  | Binary { op; size; src; dst } ->
      let state1, new_src = replace_operand ctx state src in
      let state2, new_dst = replace_operand ctx state1 dst in
      (state2, Binary { op; size; src = new_src; dst = new_dst })
  | Cmp (size, op1, op2) ->
      let state1, new_op1 = replace_operand ctx state op1 in
      let state2, new_op2 = replace_operand ctx state1 op2 in
      (state2, Cmp (size, new_op1, new_op2))
  | Idiv (size, operand) ->
      let state1, new_oper = replace_operand ctx state operand in
      (state1, Idiv (size, new_oper))
  | Div (size, operand) ->
      let state1, new_oper = replace_operand ctx state operand in
      (state1, Div (size, new_oper))
  | Test (size, operand) ->
      let state1, new_oper = replace_operand ctx state operand in
      (state1, Test (size, new_oper))
  | MulHigh (size, operand) ->
      let state1, new_oper = replace_operand ctx state operand in
      (state1, MulHigh (size, new_oper))
  | UMulHigh (size, operand) ->
      let state1, new_oper = replace_operand ctx state operand in
      (state1, UMulHigh (size, new_oper))
  | SignExtend r ->
      let state1, new_src = replace_operand ctx state r.src in
      let state2, new_dst = replace_operand ctx state1 r.dst in
      (state2, SignExtend { r with src = new_src; dst = new_dst })
  | ZeroExtend r ->
      let state1, new_src = replace_operand ctx state r.src in
      let state2, new_dst = replace_operand ctx state1 r.dst in
      (state2, ZeroExtend { r with src = new_src; dst = new_dst })
  | Movsx (ss, ds, src, dst) ->
      let state1, new_src = replace_operand ctx state src in
      let state2, new_dst = replace_operand ctx state1 dst in
      (state2, Movsx (ss, ds, new_src, new_dst))
  | Movzx (ss, ds, src, dst) ->
      let state1, new_src = replace_operand ctx state src in
      let state2, new_dst = replace_operand ctx state1 dst in
      (state2, Movzx (ss, ds, new_src, new_dst))
  | Lea (src, dst) ->
      let state1, new_src = replace_operand ctx state src in
      let state2, new_dst = replace_operand ctx state1 dst in
      (state2, Lea (new_src, new_dst))
  | LeaIndexed (base, index, scale, dst) ->
      let state1, new_base = replace_operand ctx state base in
      let state2, new_index = replace_operand ctx state1 index in
      let state3, new_dst = replace_operand ctx state2 dst in
      (state3, LeaIndexed (new_base, new_index, scale, new_dst))
  | SetCC (code, op) ->
      let state1, new_op = replace_operand ctx state op in
      (state1, SetCC (code, new_op))
  | ( Ret | Cdq _ | Label _ | JmpCC _ | Jmp _ | DeallocateStack _
    | AllocateStack _ | Call _ ) as other ->
      (state, other)
  | Push op ->
      let state1, new_op = replace_operand ctx state op in
      (state1, Push new_op)
  | CallIndirect op ->
      let state1, new_op = replace_operand ctx state op in
      (state1, CallIndirect new_op)

let replace_pseudos_in_tl (ctx : Context.t) = function
  | Function { name; global; instructions } ->
      let init_state = { current_offset = 0; offset_map = StringMap.empty } in
      let final_state, fixed_instructions =
        (* rewrite each instruction, tracking current offset/stack slot map as
           we go *)
        List.fold_left_map (replace_pseudo_in_instruction ctx) init_state instructions
      in
      Symbols.set_bytes_required ctx.symbols name final_state.current_offset;
      Function { name; global; instructions = fixed_instructions }
  | static_var -> static_var

let replace_pseudos (ctx : Context.t) (Program top_levels) =
  let fixed_defs = List.map (replace_pseudos_in_tl ctx) top_levels in
  Program fixed_defs
