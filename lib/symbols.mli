type initial_value =
  | Tentative
  | Initial of Int64.t
  | NoInitializer
  | AggregateInit of Types.static_init list

type identifier_attrs =
  | FunAttr of { defined : bool; global : bool; stack_frame_size : int }
  | StaticAttr of { init : initial_value; global : bool }
  | LocalAttr

type entry = { t : Types.t; attrs : identifier_attrs }

(* Per-compilation symbol tables. Create with [new_tables]; owned by Context.
   Every function takes the tables explicitly (no global state). *)
type tables = {
  symbols : (string, entry) Hashtbl.t;
  address_taken : (string, unit) Hashtbl.t;
}

val new_tables : unit -> tables

val mark_address_taken : tables -> string -> unit
val is_address_taken : tables -> string -> bool

val add_automatic_var : tables -> string -> t:Types.t -> unit

val add_static_var :
  tables -> string -> t:Types.t -> init:initial_value -> global:bool -> unit

val add_fun : tables -> string -> t:Types.t -> defined:bool -> global:bool -> unit
val get : tables -> string -> entry
val get_opt : tables -> string -> entry option
val is_global : tables -> string -> bool
val is_static : tables -> string -> bool
val bindings : tables -> (string * entry) list
val is_defined : tables -> string -> bool
val set_bytes_required : tables -> string -> int -> unit
val get_bytes_required : tables -> string -> int
