open Occc
open Cmdliner

let current_platform =
  lazy
    (let uname_output =
       let ic = Unix.open_process_in "uname" in
       let result = In_channel.input_all ic in
       let _ = Unix.close_process_in ic in
       String.lowercase_ascii result
     in
     if String.starts_with ~prefix:"linux" uname_output then Settings.Linux
     else Settings.OS_X)

let error msg =
  prerr_endline ("occc: error: " ^ msg);
  exit 1

let do_compile target debug opt_level no_regalloc ssa stage output files =
  if opt_level < 0 || opt_level > 1 then
    failwith
      (Printf.sprintf "unsupported optimization level %d (expected 0 or 1)"
         opt_level);
  let target =
    match target with Some t -> t | None -> Lazy.force current_platform
  in
  let settings =
    { Settings.platform = target; debug; opt_level; regalloc = not no_regalloc; ssa }
  in
  Driver.compile_files ~settings stage output files

let driver target debug opt_level no_regalloc ssa stage output files =
  try do_compile target debug opt_level no_regalloc ssa stage output files with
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
  let doc = "Choose target platform (default: auto-detect via uname)" in
  let target = Arg.enum [ ("linux", Settings.Linux); ("osx", Settings.OS_X) ] in
  Arg.(value & opt (some target) None & info [ "t"; "target" ] ~doc)

let debug =
  let doc =
    "Write debug dumps: AST, TACKY, CFG (blocks/dominators/loops), pre/post-register-allocation assembly and \
     interference-graph DOT files."
  in
  Arg.(value & flag & info [ "d" ] ~doc)

let opt_level =
  let doc = "Optimization level: 0 (none) or 1 (TACKY optimizations)." in
  Arg.(value & opt int 0 & info [ "O" ] ~docv:"LEVEL" ~doc)

let no_regalloc =
  let doc = "Disable register allocation (keep every value on the stack)." in
  Arg.(value & flag & info [ "no-regalloc" ] ~doc)

let ssa =
  let doc = "Construct SSA form (phi nodes), then lower it before optimizing." in
  Arg.(value & flag & info [ "ssa" ] ~doc)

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
      const driver $ target $ debug $ opt_level $ no_regalloc $ ssa $ stage
      $ output $ src_files)

let main () = exit (Cmd.eval cmd)
let () = main ()
