(* The integer family. Plain [Char] is signed on this target (matching gcc on
   x86-64). Values are represented everywhere as Int64 bit patterns normalized
   to their type (see [normalize]); OCaml's 63-bit int cannot hold unsigned
   long values. *)
type t =
  | Char
  | SChar
  | UChar
  | Short
  | UShort
  | Int
  | UInt
  | Long
  | ULong
  | Pointer of t
  | Array of t * int (* element type, element count *)
  | Structure of string (* struct tag; layout lives in [struct_table] *)
  | Void
  | FunType of { param_types : t list; ret_type : t }
[@@deriving show]

(* Struct layouts, keyed by tag. Filled by the type checker as struct
   definitions are encountered; consulted for member offsets and sizes. *)
type struct_member = {
  member_name : string;
  member_type : t;
  member_offset : int;
}

type struct_def = {
  members : struct_member list;
  struct_size : int;
  struct_align : int;
}

exception Incomplete_type of string

let struct_table : (string, struct_def) Hashtbl.t = Hashtbl.create 8

(* Internal tag keys (see the parser's tag scope) are mapped back to their
   source spelling for diagnostics and pretty-printing. *)
let tag_names : (string, string) Hashtbl.t = Hashtbl.create 8

let register_tag_name key name = Hashtbl.replace tag_names key name

let tag_display key =
  match Hashtbl.find_opt tag_names key with Some name -> name | None -> key

(* Defined enum tags. Every enum type is compatible with [Int] on this target;
   the table only records which tags have been defined so a later `enum E`
   specifier can be validated. Keys are the parser's unique internal tags. *)
let enum_table : (string, unit) Hashtbl.t = Hashtbl.create 8
let define_enum tag = Hashtbl.replace enum_table tag ()
let enum_defined tag = Hashtbl.mem enum_table tag

let reset_structs () =
  Hashtbl.reset struct_table;
  Hashtbl.reset enum_table;
  Hashtbl.reset tag_names

let get_struct_opt tag = Hashtbl.find_opt struct_table tag

let get_struct tag =
  match get_struct_opt tag with
  | Some def -> def
  | None ->
      raise
        (Incomplete_type
           (Printf.sprintf "struct %s is incomplete" (tag_display tag)))

(* A type is complete when every object it contains has a known size. Pointers
   are always complete, even when their pointee is not. *)
let rec is_complete = function
  | Char | SChar | UChar | Short | UShort | Int | UInt | Long | ULong
  | Pointer _ ->
      true
  | Array (elem, n) -> n >= 0 && is_complete elem
  | Structure tag -> Option.is_some (get_struct_opt tag)
  | Void | FunType _ -> false

let rec size = function
  | Char | SChar | UChar -> 1
  | Short | UShort -> 2
  | Int | UInt -> 4
  | Long | ULong | Pointer _ -> 8
  | Array (elem, n) ->
      if n < 0 then raise (Incomplete_type "array has unknown size")
      else size elem * n
  | Structure tag -> (get_struct tag).struct_size
  | Void -> failwith "Internal error: void has no object size"
  | FunType _ -> failwith "Internal error: function type has no object size"

(* x86-64 System V: a scalar's alignment equals its size (capped at 8); an
   array aligns like its element; a struct like its most-aligned member. *)
let rec alignment = function
  | Char | SChar | UChar -> 1
  | Short | UShort -> 2
  | Int | UInt -> 4
  | Long | ULong | Pointer _ -> 8
  | Array (elem, _) -> alignment elem
  | Structure tag -> (get_struct tag).struct_align
  | Void | FunType _ -> failwith "Internal error: type has no alignment"

let is_signed = function
  | Char | SChar | Short | Int | Long -> true
  | UChar | UShort | UInt | ULong | Pointer _ -> false
  | Array _ | Structure _ ->
      failwith "Internal error: aggregate has no signedness"
  | Void -> failwith "Internal error: void has no signedness"
  | FunType _ -> failwith "Internal error: function type has no signedness"

let is_unsigned t = not (is_signed t)

let is_array = function Array _ -> true | _ -> false
let is_structure = function Structure _ -> true | _ -> false
let is_aggregate = function Array _ | Structure _ -> true | _ -> false
let is_funtype = function FunType _ -> true | _ -> false

let is_integer = function
  | Char | SChar | UChar | Short | UShort | Int | UInt | Long | ULong -> true
  | Pointer _ | Array _ | Structure _ | Void | FunType _ -> false

(* Integer promotions: every type narrower than int becomes int (all its
   values fit). Types at least as wide as int are unchanged. *)
let promote = function
  | Char | SChar | UChar | Short | UShort -> Int
  | t -> t

(* Usual arithmetic conversions for operands already promoted. Same size:
   the unsigned type wins. Different sizes: the wider type wins (a wider
   signed type represents every value of a narrower unsigned one). *)
let common_type t1 t2 =
  let t1 = promote t1 and t2 = promote t2 in
  if t1 = t2 then t1
  else if size t1 = size t2 then if is_unsigned t1 then t1 else t2
  else if size t1 > size t2 then t1
  else t2

(* Reinterpret a bit pattern as a value of type [t]: narrow types keep only
   their low bytes, sign- or zero-extended to 64 bits. *)
let normalize t v =
  let open Int64 in
  match t with
  | Char | SChar -> of_int32 (Int32.shift_right (Int32.shift_left (to_int32 v) 24) 24)
  | UChar -> logand v 0xFFL
  | Short -> of_int32 (Int32.shift_right (Int32.shift_left (to_int32 v) 16) 16)
  | UShort -> logand v 0xFFFFL
  | Int -> of_int32 (to_int32 v)
  | UInt -> logand v 0xFFFFFFFFL
  | Long | ULong | Pointer _ -> v
  | Array _ | Structure _ ->
      failwith "Internal error: cannot normalize an aggregate"
  | Void -> failwith "Internal error: cannot normalize void"
  | FunType _ -> failwith "Internal error: cannot normalize a function type"

let rec to_string = function
  | Char -> "char"
  | SChar -> "signed char"
  | UChar -> "unsigned char"
  | Short -> "short"
  | UShort -> "unsigned short"
  | Int -> "int"
  | UInt -> "unsigned int"
  | Long -> "long"
  | ULong -> "unsigned long"
  | Pointer t -> to_string t ^ "*"
  | Array (elem, n) -> to_string elem ^ "[" ^ string_of_int n ^ "]"
  | Structure tag -> "struct " ^ tag_display tag
  | Void -> "void"
  | FunType _ -> "function"

let round_up n a = if a = 0 then n else ((n + a - 1) / a) * a

(* Lay out a struct's members with System V alignment and register it. Called
   when a struct definition is parsed, so later sizeof/array-dimension uses
   can see the layout. Members arrive in declaration order. *)
let define_struct tag members =
  if members = [] then failwith "Empty struct is not supported";
  let names = Hashtbl.create (List.length members) in
  List.iter
    (fun (name, t) ->
      if Hashtbl.mem names name then
        raise (Failure ("Duplicate struct member '" ^ name ^ "'"));
      Hashtbl.replace names name ();
      if not (is_complete t) then
        raise
          (Incomplete_type
             (Printf.sprintf "member '%s' has an incomplete type" name)))
    members;
  let offset = ref 0 and max_align = ref 1 in
  let layout =
    List.map
      (fun (name, t) ->
        let a = alignment t in
        if a > !max_align then max_align := a;
        offset := round_up !offset a;
        let m =
          { member_name = name; member_type = t; member_offset = !offset }
        in
        offset := !offset + size t;
        m)
      members
  in
  let def =
    {
      members = layout;
      struct_size = round_up !offset !max_align;
      struct_align = !max_align;
    }
  in
  Hashtbl.replace struct_table tag def

(* A piece of a static object's initializer: a scalar value rendered at its
   type's width, or a run of zero bytes (padding / zero-fill). Aggregates are
   flattened into a list of these in layout order. *)
type static_init =
  | InitValue of Int64.t * t
  | InitZero of int
  | InitAddr of string * int * int
      (* address of a static object / string literal: symbol, byte offset,
         and the width of the slot being initialized *)
[@@deriving show]
