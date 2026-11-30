(* [compile ?base stage src_file] runs the pipeline on [src_file]. Output files
   (assembly and debug dumps) are derived from [base], which defaults to
   [src_file]; separating them lets the driver feed a temporary preprocessed
   input while keeping outputs next to the original source. *)
val compile : ?base:string -> ?settings:Settings.t -> Settings.stage -> string -> unit
