(** Conservative disjointness of TACKY load and store byte ranges. *)

type t

(** Analyze one function body. Rebuild after changing its instructions. *)
val analyze : Context.t -> Tacky.instruction list -> t

(** [disjoint t a a_width b b_width] proves that the two accesses cannot
    share a byte. Addresses are operands from loads and stores in the
    analyzed body. A nonpositive width or an unproved relationship returns
    false. The caller must separately track the availability of any cached
    load result across definitions, memory writes, and calls. *)
val disjoint : t -> Tacky.tacky_val -> int -> Tacky.tacky_val -> int -> bool
