(* Tentative: no initializer tentative variable Initial: variable definitions
   with an NoInitializer NoInitializer: extern variables *)
type initial_value =
  | Tentative
  | Initial of Int64.t
  | NoInitializer
  | AggregateInit of Types.static_init list

type identifier_attrs =
  | FunAttr of { defined : bool; global : bool; stack_frame_size : int }
  | StaticAttr of { init : initial_value; global : bool }
  | LocalAttr

(* stack_frame_size is the function's stack frame size, meanless with
   variables *)
type entry = { t : Types.t; attrs : identifier_attrs }

(* Per-compilation symbol tables, owned by the caller (see Context). No global
   state: every function takes the tables explicitly. *)
type tables = {
  symbols : (string, entry) Hashtbl.t;
  address_taken : (string, unit) Hashtbl.t;
}

let new_tables () =
  { symbols = Hashtbl.create 20; address_taken = Hashtbl.create 8 }

(* Variables whose address is taken must live in memory, never registers. *)
let mark_address_taken tbl name = Hashtbl.replace tbl.address_taken name ()
let is_address_taken tbl name = Hashtbl.mem tbl.address_taken name

let modify tbl k f =
  let v = Hashtbl.find tbl.symbols k in
  let v' = f v in
  Hashtbl.replace tbl.symbols k v'

(* since global declarations can present much times, we use replace instead of
   add to avoid entry presents more than once *)
let add_automatic_var tbl name ~t =
  Hashtbl.replace tbl.symbols name { t; attrs = LocalAttr }

let add_static_var tbl name ~t ~init ~global =
  let var_attr = StaticAttr { init; global } in
  Hashtbl.replace tbl.symbols name { t; attrs = var_attr }

let add_fun tbl name ~t ~defined ~global =
  let fun_attr = FunAttr { global; defined; stack_frame_size = 0 } in
  Hashtbl.replace tbl.symbols name { t; attrs = fun_attr }

let get tbl name = Hashtbl.find tbl.symbols name
let get_opt tbl name = Hashtbl.find_opt tbl.symbols name

let is_global tbl name =
  match (get tbl name).attrs with
  | LocalAttr -> false
  | StaticAttr { global; _ } -> global
  | FunAttr { global; _ } -> global

(* check for storage duration *)
let is_static tbl name =
  try
    match (get tbl name).attrs with
    | LocalAttr -> false
    | StaticAttr _ -> true
    | FunAttr _ ->
        failwith "Internal error: functions do not have storage duration"
  with Not_found -> false

let bindings tbl = Hashtbl.to_seq tbl.symbols |> List.of_seq
let is_defined tbl name =
  match get_opt tbl name with
  | Some { attrs = FunAttr { defined; _ }; _ } -> defined
  | Some { attrs = StaticAttr { init; _ }; _ } -> init <> NoInitializer
  | _ -> false

(* management function stack frame size *)
let set_bytes_required tbl name bytes_requires =
  let update_bytes = function
    | { t; attrs = FunAttr f } ->
        { t; attrs = FunAttr { f with stack_frame_size = bytes_requires } }
    | _ -> failwith "Internal error: not a function"
  in
  modify tbl name update_bytes

let get_bytes_required tbl name =
  match Hashtbl.find tbl.symbols name with
  | { attrs = FunAttr f; _ } -> f.stack_frame_size
  | _ -> failwith "Internal error: not a function"
