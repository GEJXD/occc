open Occc
open Cmdliner

let current_platform =
  let uname_output =
    let ic = Unix.open_process_in "uname" in
    let result = In_channel.input_all ic in
    let _ = Unix.close_process_in ic in
    String.lowercase_ascii result
  in
  if String.starts_with ~prefix:"linux" uname_output then Settings.Linux
  else Settings.OS_X

let replace_extension filename new_extension =
  Filename.chop_extension filename ^ new_extension

let safe_remove f = try Sys.remove f with Sys_error _ -> ()

let run_command cmd args =
  if Sys.command (Filename.quote_command cmd args) <> 0 then
    failwith ("Command failed: " ^ cmd)

(* Preprocess with gcc -E, keeping line markers so the lexer can report
   diagnostics against the original source file. *)
let preprocess src =
  let ext = Filename.extension src in
  if ext <> ".c" && ext <> ".h" then
    failwith "Expected C source file with .c or .h";
  let output = replace_extension src ".i" in
  run_command "gcc" [ "-E"; src; "-o"; output ];
  output

let with_preprocessed src f =
  let p = preprocess src in
  Fun.protect ~finally:(fun () -> safe_remove p) (fun () -> f p)

(* Compile one source file to assembly; returns the .s path. *)
let compile_file_to_asm ?dst src =
  with_preprocessed src (fun p ->
      Compile.compile Settings.Assembly p;
      let produced = replace_extension p ".s" in
      match dst with
      | Some d when d <> produced ->
          Sys.rename produced d;
          d
      | _ -> produced)

(* Compile one source file to an object file; returns the .o path. *)
let compile_file_to_obj ?dst src =
  let asm = compile_file_to_asm src in
  let target =
    match dst with Some d -> d | None -> replace_extension src ".o"
  in
  run_command "gcc" [ "-c"; asm; "-o"; target ];
  if not !Settings.debug then safe_remove asm;
  target

let error msg =
  prerr_endline ("occc: error: " ^ msg);
  exit 1

let do_compile target debug opt_level no_regalloc stage output files =
  Settings.platform := target;
  Settings.debug := debug;
  Settings.opt_level := opt_level;
  Settings.regalloc := not no_regalloc;
  if files = [] then failwith "no input files";
  let single = List.length files = 1 in
  match stage with
  | Settings.Executable ->
      let objs = List.map (fun src -> compile_file_to_obj src) files in
      let exe = match output with Some o -> o | None -> "a.out" in
      run_command "gcc" (objs @ [ "-o"; exe ]);
      if not debug then List.iter safe_remove objs
  | Settings.Obj ->
      List.iter
        (fun src ->
          let dst =
            match output with Some o when single -> o | _ -> replace_extension src ".o"
          in
          ignore (compile_file_to_obj ~dst src))
        files
  | Settings.Assembly ->
      List.iter
        (fun src ->
          let dst =
            match output with Some o when single -> o | _ -> replace_extension src ".s"
          in
          ignore (compile_file_to_asm ~dst src))
        files
  | _ ->
      (* lex / parse / validate / tacky / codegen: run the pipeline for its
         dumps and side effects only *)
      List.iter
        (fun src -> with_preprocessed src (fun p -> Compile.compile stage p))
        files

let driver target debug opt_level no_regalloc stage output files =
  try do_compile target debug opt_level no_regalloc stage output files with
  | Lexer.LexError msg -> error msg
  | Parser.ParserError msg -> error msg
  | Types.Incomplete_type msg -> error msg
  | Not_found -> error "internal error: missing symbol or type (Not_found)"
  | Invalid_argument msg -> error ("internal error: " ^ msg)
  | Failure msg -> error msg
  | Sys_error msg -> error msg

(* Command-line options *)
let stage =
  let lex = (Settings.Lex, Arg.info [ "lex" ] ~doc:"Run the lexer") in
  let parse = (Settings.Parse, Arg.info [ "parse" ] ~doc:"Run the lexer and parser") in
  let validate =
    (Settings.Validate, Arg.info [ "validate" ] ~doc:"Run through semantic analysis")
  in
  let tacky =
    (Settings.Tacky, Arg.info [ "tacky" ] ~doc:"Run through TACKY generation")
  in
  let codegen =
    ( Settings.Codegen,
      Arg.info [ "codegen" ] ~doc:"Run through code generation (no assembly emit)" )
  in
  let assembly =
    (Settings.Assembly, Arg.info [ "s"; "S" ] ~doc:"Stop before assembling (keep .s)")
  in
  let obj =
    (Settings.Obj, Arg.info [ "c" ] ~doc:"Stop before linking (keep .o)")
  in
  Arg.(value & vflag Settings.Executable [ lex; parse; validate; tacky; obj; codegen; assembly ])

let target =
  let doc = "Choose target platform" in
  let target = Arg.enum [ ("linux", Settings.Linux); ("osx", Settings.OS_X) ] in
  Arg.(value & opt target current_platform & info [ "t"; "target" ] ~doc)

let debug =
  let doc =
    "Write debug dumps: AST, TACKY, pre/post-register-allocation assembly and \
     interference-graph DOT files."
  in
  Arg.(value & flag & info [ "d" ] ~doc)

let opt_level =
  let doc = "Optimization level: 0 (none) or 1 (TACKY optimizations)." in
  Arg.(value & opt int 0 & info [ "O" ] ~docv:"LEVEL" ~doc)

let no_regalloc =
  let doc = "Disable register allocation (keep every value on the stack)." in
  Arg.(value & flag & info [ "no-regalloc" ] ~doc)

let output =
  let doc = "Place the output into $(docv)." in
  Arg.(value & opt (some string) None & info [ "o" ] ~docv:"FILE" ~doc)

let src_files =
  Arg.(value & pos_all non_dir_file [] & info [] ~docv:"FILES")

let cmd =
  let doc = "A not-quite-C compiler" in
  let info = Cmd.info "occc" ~doc ~version:"0.2.0" in
  Cmd.v info
    Term.(
      const driver $ target $ debug $ opt_level $ no_regalloc $ stage $ output
      $ src_files)

let main () = exit (Cmd.eval cmd)
let () = main ()