let read_source src_file =
  In_channel.with_open_text src_file In_channel.input_all

let run_lex src_file source = Lexer.lexer ~file:src_file source

let run_parse tokens =
  let ast = Parser.parser tokens in
  if !Settings.debug then Ast_print.print_program ast;
  ast

let run_validate ast =
  let resolved = Resolve.resolve ast in
  let typed = Typecheck.typecheck resolved in
  Label_loops.label_loops typed

let run_tacky src_file ast =
  let tacky = Tacky_gen.tacky_gen ast in
  Tacky_print.debug_print_tacky src_file tacky;
  tacky

let run_codegen src_file tacky =
  let tacky =
    if !Settings.opt_level >= 1 then Tacky_opt.optimize_program tacky else tacky
  in
  let asm = Codegen.codegen tacky in
  if !Settings.debug then
    Emit.emit (Filename.chop_extension src_file ^ ".prealloc.debug.s") asm;
  let asm =
    if !Settings.regalloc then Regalloc.allocate_program ~dump_prefix:src_file asm
    else asm
  in
  let asm = Replace_pseudos.replace_pseudos asm in
  let asm = Instruction_fixup.fixup_program asm in
  let asm = Peephole.optimize_program asm in
  let asm = Instruction_fixup.layout_frame_program asm in
  if !Settings.debug then
    Emit.emit (Filename.chop_extension src_file ^ ".postalloc.debug.s") asm;
  asm

let emit_assembly src_file asm =
  let asm_filename = Filename.chop_extension src_file ^ ".s" in
  Emit.emit asm_filename asm

(* 管道状态：表示当前执行到哪一阶段及其结果 *)
type pipeline_state =
  | After_lex of Tokens.located list
  | After_parse of Ast.t
  | After_validate of Ast.t
  | After_tacky of Tacky.t
  | After_codegen of Assembly.t

let state_rank = function
  | After_lex _ -> 0
  | After_parse _ -> 1
  | After_validate _ -> 2
  | After_tacky _ -> 3
  | After_codegen _ -> 4

(* 目标 stage 需要推进到的最小 state 等级 *)
let required_rank = function
  | Settings.Lex -> 0
  | Settings.Parse -> 1
  | Settings.Validate -> 2
  | Settings.Tacky -> 3
  | Settings.Codegen | Settings.Assembly | Settings.Obj | Settings.Executable ->
      4

let advance src_file = function
  | After_lex tokens -> After_parse (run_parse tokens)
  | After_parse ast -> After_validate (run_validate ast)
  | After_validate ast -> After_tacky (run_tacky src_file ast)
  | After_tacky tacky -> After_codegen (run_codegen src_file tacky)
  | After_codegen _ -> assert false

let rec run_until target src_file state =
  if state_rank state >= required_rank target then state
  else run_until target src_file (advance src_file state)

let compile stage src_file =
  (* each source file is its own translation unit *)
  Symbols.reset ();
  Unique_ids.reset ();
  Types.reset_structs ();
  Typecheck.reset ();
  let state =
    run_until stage src_file
      (After_lex (run_lex src_file (read_source src_file)))
  in
  match (state, stage) with
  | After_codegen asm, (Settings.Assembly | Settings.Obj | Settings.Executable)
    ->
      emit_assembly src_file asm
  | After_lex tokens, Settings.Lex ->
      List.iter
        (fun { Tokens.token; pos } ->
          Printf.printf "%s:%d:%d: %s\n" pos.Lexing.pos_fname
            pos.Lexing.pos_lnum
            (pos.Lexing.pos_cnum - pos.Lexing.pos_bol + 1)
            (Lexer.token_to_string token))
        tokens
  | _ -> ()
