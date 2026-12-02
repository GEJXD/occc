open Tacky

(* Keep object identity separate from the value of a pointer variable. Two
   unrelated pointer values may still point into the same object. *)
type base = Object of string * int option | Pointer_value of string
type address = { base : base; offset : int64 }
type fact = Address of address | Integer of int64

type binding =
  | Definition of { block : int; index : int }
  | Known of fact
  | Unknown

type t = (string, binding) Hashtbl.t

let ( let* ) = Option.bind

let local_type (ctx : Context.t) name =
  match Symbols.get_opt ctx.symbols name with
  | Some { attrs = LocalAttr; t }
    when not (Symbols.is_address_taken ctx.symbols name) -> Some t
  | _ -> None

let value_type (ctx : Context.t) = function
  | Constant (_, ty) -> Some ty
  | Var name -> (
      match Symbols.get_opt ctx.symbols name with Some entry -> Some entry.t | None -> None)

let pointer_value name = Address { base = Pointer_value name; offset = 0L }

let known_fact bindings name =
  match Hashtbl.find_opt bindings name with Some (Known fact) -> Some fact | _ -> None

let fact_of bindings = function
  | Constant (c, ty) when Types.is_integer ty -> Some (Integer (Types.normalize ty c))
  | Constant _ -> None
  | Var name -> known_fact bindings name

let address_of bindings = function
  | Var name -> (
      match Hashtbl.find_opt bindings name with Some (Known (Address a)) -> Some a | _ -> None)
  | Constant _ -> None

let checked_add a b =
  let sum = Int64.add a b in
  if (b > 0L && sum < a) || (b < 0L && sum > a) then None else Some sum

let scaled_offset index scale =
  let scale = Int64.of_int scale in
  if scale <= 0L || index > Int64.div Int64.max_int scale
     || index < Int64.div Int64.min_int scale
  then None
  else Some (Int64.mul index scale)

let offset_address t ptr offset =
  let* address = address_of t ptr in
  let* offset = checked_add address.offset offset in
  Some (Address { address with offset })

let rec object_size types = function
  | Types.Array (element, count) ->
      let* size = object_size types element in
      if count <= 0 || count > max_int / size then None else Some (count * size)
  | ty when Types.is_complete types ty ->
      let size = Types.size types ty in
      if size > 0 then Some size else None
  | _ -> None

let object_address (ctx : Context.t) name =
  match Symbols.get_opt ctx.symbols name with
  | Some { attrs = ((LocalAttr | StaticAttr _) as attrs); t } ->
      let size =
        match attrs with
        | Symbols.StaticAttr { init = NoInitializer; _ } -> None
        | _ -> object_size ctx.types t
      in
      Some (Address { base = Object (name, size); offset = 0L })
  | _ -> None

let index_constant (ctx : Context.t) bindings = function
  | Constant (c, ty) when Types.is_integer ty && Types.normalize ty c = c -> Some c
  | Var name as v -> (
      match (value_type ctx v, known_fact bindings name) with
      | Some ty, Some (Integer c)
        when Types.is_integer ty && Types.size ctx.types ty = 8 -> Some c
      | _ -> None)
  | _ -> None

let definition_fact (ctx : Context.t) bindings ty instr =
  match (ty, instr) with
  | _, Copy { src; _ } -> (
      match (ty, fact_of bindings src) with
      | Types.Pointer _, (Some (Address _) as fact) -> fact
      | _, Some (Integer c) when Types.is_integer ty -> (
          match value_type ctx src with
          | Some src_ty when Types.size ctx.types ty = Types.size ctx.types src_ty ->
              Some (Integer (Types.normalize ty c))
          | _ -> None)
      | _ -> None)
  | Types.Pointer _, AddrOf { src; _ } -> object_address ctx src
  | Types.Pointer _, AddPtr { ptr; index; scale; _ } ->
      let* index = index_constant ctx bindings index in
      let* offset = scaled_offset index scale in
      offset_address bindings ptr offset
  | Types.Pointer _, Binary { op = Add; src1; src2 = Constant (offset, Types.Pointer _); _ } ->
      (* Algebraic simplification lowers constant AddPtr to a byte add. *)
      offset_address bindings src1 offset
  | _ -> None

let destination = function
  | Unary { dst; _ } | Binary { dst; _ } | Copy { dst; _ }
  | SignExtend { dst; _ } | ZeroExtend { dst; _ } | Truncate { dst; _ }
  | AddrOf { dst; _ } | Load { dst; _ } | AddPtr { dst; _ } | FunCall { dst; _ }
  | Phi { dst; _ } -> Some dst
  | _ -> None

let analyze ctx body =
  let cfg = Cfg.build body in
  let bindings = Hashtbl.create 32 in
  let iter_block (block : Cfg.block) f =
    for index = block.start to block.start + block.len - 1 do
      f index cfg.instrs.(index)
    done
  in
  Array.iter
    (fun (block : Cfg.block) ->
      iter_block block (fun index instr ->
          (match instr with
          | AddrOf { src; _ } -> Hashtbl.replace bindings src Unknown
          | _ -> ());
          match destination instr with
          | Some (Var name) ->
              let binding =
                if Hashtbl.mem bindings name then Unknown
                else Definition { block = block.id; index }
              in
              Hashtbl.replace bindings name binding
          | _ -> ()))
    cfg.blocks;
  (* A known definition must reach every access and every operand read used
     to derive another fact. A sole definition on one branch or after a
     read of an incoming value is insufficient. Phi inputs define no facts. *)
  List.iter
    (fun block ->
      iter_block cfg.blocks.(block) (fun index instr ->
          let check = function
            | Var name -> (
                match Hashtbl.find_opt bindings name with
                | Some (Definition def)
                  when (if def.block = block then def.index >= index
                        else not (Cfg.dominates cfg def.block block)) ->
                    Hashtbl.replace bindings name Unknown
                | None -> (
                    (* No body definition: an unescaped pointer can be a live-in. *)
                    match local_type ctx name with
                    | Some (Types.Pointer _) -> Hashtbl.add bindings name (Known (pointer_value name))
                    | _ -> ())
                | _ -> ())
            | Constant _ -> ()
          in
          match instr with
          | Copy { src; _ } | Load { src; _ } -> check src
          | Store { dst; _ } -> check dst
          | AddPtr { ptr; index; _ } ->
              check ptr;
              check index
          | Binary { op = Add; src1; _ } -> check src1
          | _ -> ()))
    cfg.rpo;
  (* Reverse postorder visits dominating definitions before their uses.
     Definitions in loops establish facts only from already stable inputs.
     An opaque pointer defined once in the entry can serve as its own base. *)
  List.iter
    (fun id ->
      let block = cfg.blocks.(id) in
      let once = id = cfg.entry && block.preds = [] in
      iter_block block (fun _ instr ->
          match destination instr with
          | Some (Var name) -> (
              match Hashtbl.find_opt bindings name with
              | Some (Definition _) ->
                  let binding =
                    match local_type ctx name with
                    | Some ty -> (
                        match (ty, definition_fact ctx bindings ty instr) with
                        | _, Some fact -> Known fact
                        | Types.Pointer _, None when once -> Known (pointer_value name)
                        | _ -> Unknown)
                    | None -> Unknown
                  in
                  Hashtbl.replace bindings name binding
              | _ -> ())
          | _ -> ()))
    cfg.rpo;
  bindings

let access t value width =
  if width <= 0 then None
  else
    let* addr = address_of t value in
    let* limit = checked_add addr.offset (Int64.of_int width) in
    Some (addr, limit)

let disjoint t a a_width b b_width =
  match (access t a a_width, access t b b_width) with
  | Some (a, a_limit), Some (b, b_limit) -> (
      if a.base = b.base then a_limit <= b.offset || b_limit <= a.offset
      else
        match (a.base, b.base) with
        | Object (_, Some a_size), Object (_, Some b_size) ->
            a.offset >= 0L && a_limit <= Int64.of_int a_size
            && b.offset >= 0L && b_limit <= Int64.of_int b_size
        | _ -> false)
  | _ -> false
