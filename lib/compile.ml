let read_source src_file =
  In_channel.with_open_text src_file In_channel.input_all

let run_lex src_file source = Lexer.lexer ~file:src_file source

let run_parse (ctx : Context.t) tokens =
  let ast = Parser.parser ctx tokens in
  if ctx.settings.debug then Ast_print.print_program ctx ast;
  ast

let run_validate ctx ast =
  let resolved = Resolve.resolve ctx ast in
  let typed = Typecheck.typecheck ctx resolved in
  Label_loops.label_loops ctx typed

let run_tacky ctx base ast =
  let tacky = Tacky_gen.tacky_gen ctx ast in
  Tacky_print.debug_print_tacky ctx base tacky;
  tacky

let run_codegen (ctx : Context.t) base tacky =
  let tacky =
    if ctx.settings.ssa then
      let (Tacky.Program tls) = tacky in
      let chan =
        if ctx.settings.debug then
          Some (open_out (Filename.chop_extension base ^ ".debug.ssa.tacky"))
        else None
      in
      let tls =
        List.map
          (function
            | Tacky.Function f ->
                let ssa =
                  Ssa.construct ctx f.params f.body
                  |> Value_range.optimize ctx
                  |> Sccp.optimize ctx
                  |> Gvn.optimize ctx
                  |> Scalar_iv.optimize ctx
                  |> Pre.optimize ctx
                  |> Ssa.cleanup ctx
                in
                (match chan with
                | Some c ->
                    Tacky_print.pp_program ctx
                      (Format.formatter_of_out_channel c)
                      (Tacky.Program [ Tacky.Function { f with body = ssa } ])
                | None -> ());
                Tacky.Function { f with body = Ssa.destroy ctx ssa }
            | sv -> sv)
          tls
      in
      (match chan with Some c -> close_out c | None -> ());
      Tacky.Program tls
    else tacky
  in
  let tacky =
    if ctx.settings.opt_level >= 1 then Tacky_opt.optimize_program ctx tacky
    else tacky
  in
  Tacky_print.debug_print_cfg ctx base tacky;
  let asm = Codegen.codegen ctx tacky in
  if ctx.settings.debug then
    Emit.emit ctx (Filename.chop_extension base ^ ".prealloc.debug.s") asm;
  let asm =
    if ctx.settings.regalloc then
      Regalloc.allocate_program ctx ~dump_prefix:base asm
    else asm
  in
  let asm = Replace_pseudos.replace_pseudos ctx asm in
  let asm = Instruction_fixup.fixup_program asm in
  let asm = Peephole.optimize_program asm in
  let asm = Instruction_fixup.layout_frame_program ctx asm in
  if ctx.settings.debug then
    Emit.emit ctx (Filename.chop_extension base ^ ".postalloc.debug.s") asm;
  asm

let emit_assembly (ctx : Context.t) base asm =
  let asm_filename = Filename.chop_extension base ^ ".s" in
  Emit.emit ctx asm_filename asm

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

let advance (ctx : Context.t) base = function
  | After_lex tokens -> After_parse (run_parse ctx tokens)
  | After_parse ast -> After_validate (run_validate ctx ast)
  | After_validate ast -> After_tacky (run_tacky ctx base ast)
  | After_tacky tacky -> After_codegen (run_codegen ctx base tacky)
  | After_codegen _ -> assert false

let rec run_until (ctx : Context.t) target base state =
  if state_rank state >= required_rank target then state
  else run_until ctx target base (advance ctx base state)

let compile ?base ?(settings = Settings.default) stage src_file =
  let base = Option.value base ~default:src_file in
  (* each source file is its own translation unit, with its own context *)
  let ctx = Context.create ~settings () in
  let state =
    run_until ctx stage base
      (After_lex (run_lex base (read_source src_file)))
  in
  match (state, stage) with
  | After_codegen asm, (Settings.Assembly | Settings.Obj | Settings.Executable)
    ->
      emit_assembly ctx base asm
  | After_lex tokens, Settings.Lex ->
      List.iter
        (fun { Tokens.token; pos } ->
          Printf.printf "%s:%d:%d: %s\n" pos.Lexing.pos_fname
            pos.Lexing.pos_lnum
            (pos.Lexing.pos_cnum - pos.Lexing.pos_bol + 1)
            (Lexer.token_to_string ctx.types token))
        tokens
  | _ -> ()
