(* File/process orchestration: preprocess, compile, assemble and link, using a
   private temporary directory for intermediates so user files are never
   clobbered. Honors $CC (default gcc). *)

val cc : unit -> string
val compile_files : ?settings:Settings.t -> Settings.stage -> string option -> string list -> unit
