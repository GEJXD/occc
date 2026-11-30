(* File/process orchestration for the compiler driver. Kept separate from the
   pure pipeline (Compile) and from the CLI (bin/main.ml).

   All intermediate files (.i, .s, .o) live in a private temporary directory so
   compiling never clobbers a user's existing sibling files; only final outputs
   (-S / -c / -o / the executable) are written to user-visible paths. In debug
   mode the assembly and debug dumps are kept next to the original source so
   they persist for inspection. *)

let cc () =
  match Sys.getenv_opt "CC" with Some c when c <> "" -> c | _ -> "gcc"

let replace_extension filename new_extension =
  Filename.chop_extension filename ^ new_extension

let safe_remove f = try Sys.remove f with Sys_error _ -> ()

let run_command cmd args =
  if Sys.command (Filename.quote_command cmd args) <> 0 then
    failwith ("Command failed: " ^ cmd)

let remove_dir d =
  (try
     Array.iter
       (fun name -> safe_remove (Filename.concat d name))
       (Sys.readdir d)
   with Sys_error _ -> ());
  try Unix.rmdir d with Unix.Unix_error _ | Sys_error _ -> ()

let with_temp_dir f =
  let d = Filename.temp_file "occc" "" in
  Sys.remove d;
  Unix.mkdir d 0o700;
  Fun.protect ~finally:(fun () -> remove_dir d) (fun () -> f d)

(* Rename when possible; fall back to copy+remove across filesystems. *)
let move_file src dst =
  if src <> dst then
    try Sys.rename src dst
    with Sys_error _ ->
      let content = In_channel.with_open_bin src In_channel.input_all in
      Out_channel.with_open_bin dst (fun oc ->
          Out_channel.output_string oc content);
      safe_remove src

(* True when a message already carries a source location (file:line:col:), as
   lex/parse/semantic errors do. *)
let has_location msg =
  let n = String.length msg in
  let is_digit c = c >= '0' && c <= '9' in
  let rec skip_digits i =
    if i < n && is_digit msg.[i] then skip_digits (i + 1) else i
  in
  let rec scan i =
    if i >= n then false
    else if msg.[i] = ':' then
      let a = skip_digits (i + 1) in
      if a > i + 1 && a < n && msg.[a] = ':' then
        let b = skip_digits (a + 1) in
        if b > a + 1 && b < n && msg.[b] = ':' then true else scan (i + 1)
      else scan (i + 1)
    else scan (i + 1)
  in
  scan 0

(* Run a per-file step; annotate errors that lack a source location with the
   file being compiled, so multi-file builds say which input failed. Located
   errors (and lex/parse exceptions) pass through unchanged. *)
let with_file src f =
  try f () with
  | Failure msg when not (has_location msg) -> failwith (src ^ ": " ^ msg)
  | Types.Incomplete_type msg -> failwith (src ^ ": " ^ msg)
  | Not_found ->
      failwith (src ^ ": internal error: missing symbol or type (Not_found)")
  | Invalid_argument msg -> failwith (src ^ ": internal error: " ^ msg)
  | Sys_error msg -> failwith (src ^ ": " ^ msg)

let compile_files ?(settings = Settings.default) stage output files =
  if files = [] then failwith "no input files";
  let single = List.length files = 1 in
  let cc = cc () in
  with_temp_dir (fun tmp ->
      let counter = ref 0 in
      let fresh ext =
        incr counter;
        Filename.concat tmp (Printf.sprintf "occc%d%s" !counter ext)
      in
      let preprocess src =
        let ext = Filename.extension src in
        if ext <> ".c" && ext <> ".h" then
          failwith "Expected C source file with .c or .h";
        let out = fresh ".i" in
        run_command cc [ "-E"; src; "-o"; out ];
        out
      in
      (* In debug mode keep outputs next to the source so dumps persist;
         otherwise everything stays in the temporary directory. *)
      let output_base src preprocessed =
        if settings.debug then src else preprocessed
      in
      let asm_of src =
        let p = preprocess src in
        let base = output_base src p in
        Compile.compile ~base ~settings Settings.Assembly p;
        Filename.chop_extension base ^ ".s"
      in
      match stage with
      | Settings.Executable ->
          let objs =
            List.map
              (fun src -> with_file src (fun () ->
                let a = asm_of src in
                let o = fresh ".o" in
                run_command cc [ "-c"; a; "-o"; o ];
                o))
              files
          in
          let exe = match output with Some o -> o | None -> "a.out" in
          run_command cc (objs @ [ "-o"; exe ])
      | Settings.Obj ->
          List.iter
            (fun src -> with_file src (fun () ->
              let dst =
                match output with
                | Some o when single -> o
                | _ -> replace_extension src ".o"
              in
              let a = asm_of src in
              run_command cc [ "-c"; a; "-o"; dst ]))
            files
      | Settings.Assembly ->
          List.iter
            (fun src -> with_file src (fun () ->
              let dst =
                match output with
                | Some o when single -> o
                | _ -> replace_extension src ".s"
              in
              let a = asm_of src in
              move_file a dst))
            files
      | _ ->
          (* lex / parse / validate / tacky / codegen: dumps and side effects *)
          List.iter
            (fun src -> with_file src (fun () ->
              let p = preprocess src in
              Compile.compile ~base:(output_base src p) ~settings stage p))
            files)
