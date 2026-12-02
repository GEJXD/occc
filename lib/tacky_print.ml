open Tacky

let comma_sep out () = Format.fprintf out ", "

let pp_unary_operator out = function
  | Complement -> Format.pp_print_string out "~"
  | Negate -> Format.pp_print_string out "-"
  | Not -> Format.pp_print_string out "!"

let pp_binary_operator out = function
  | Add -> Format.pp_print_string out "+"
  | Subtract -> Format.pp_print_string out "-"
  | Multiply -> Format.pp_print_string out "*"
  | Divide -> Format.pp_print_string out "/"
  | Mod -> Format.pp_print_string out "%"
  | BitAnd -> Format.pp_print_string out "&"
  | BitOr -> Format.pp_print_string out "|"
  | BitXor -> Format.pp_print_string out "^"
  | ShiftLeft -> Format.pp_print_string out "<<"
  | ShiftRight -> Format.pp_print_string out ">>"
  | Equal -> Format.pp_print_string out "=="
  | NotEqual -> Format.pp_print_string out "!="
  | LessThan -> Format.pp_print_string out "<"
  | LessOrEqual -> Format.pp_print_string out "<="
  | GreaterThan -> Format.pp_print_string out ">"
  | GreaterOrEqual -> Format.pp_print_string out ">="

let pp_tacky_val out = function
  | Constant (i, _) -> Format.fprintf out "%Ld" i
  | Var s -> Format.pp_print_string out s

let pp_instruction out = function
  | Return v -> (
      match v with
      | Some v -> Format.fprintf out "Return(%a)" pp_tacky_val v
      | None -> Format.pp_print_string out "Return")
  | Unary { op; src; dst } ->
      Format.fprintf out "%a = %a%a" pp_tacky_val dst pp_unary_operator op
        pp_tacky_val src
  | Binary { op; src1; src2; dst } ->
      Format.fprintf out "%a = %a %a %a" pp_tacky_val dst pp_tacky_val src1
        pp_binary_operator op pp_tacky_val src2
  | Copy { src; dst } ->
      Format.fprintf out "%a = %a" pp_tacky_val dst pp_tacky_val src
  | SignExtend { src; dst } ->
      Format.fprintf out "%a = SignExtend(%a)" pp_tacky_val dst pp_tacky_val src
  | ZeroExtend { src; dst } ->
      Format.fprintf out "%a = ZeroExtend(%a)" pp_tacky_val dst pp_tacky_val src
  | Truncate { src; dst } ->
      Format.fprintf out "%a = Truncate(%a)" pp_tacky_val dst pp_tacky_val src
  | AddrOf { src; dst } ->
      Format.fprintf out "%a = AddrOf(%s)" pp_tacky_val dst src
  | Load { src; dst } ->
      Format.fprintf out "%a = Load(%a)" pp_tacky_val dst pp_tacky_val src
  | Store { src; dst } ->
      Format.fprintf out "Store(%a, %a)" pp_tacky_val src pp_tacky_val dst
  | AddPtr { ptr; index; scale; dst } ->
      Format.fprintf out "%a = AddPtr(%a, %a, %d)" pp_tacky_val dst
        pp_tacky_val ptr pp_tacky_val index scale
  | Jump s -> Format.fprintf out "Jump(%s)" s
  | JumpIfZero (cond, target) ->
      Format.fprintf out "JumpIfZero(%a, %s)" pp_tacky_val cond target
  | JumpIfNotZero (cond, target) ->
      Format.fprintf out "JumpIfNotZero(%a, %s)" pp_tacky_val cond target
  | Label s ->
      Format.pp_print_break out 0 (-2);
      Format.fprintf out "%s:" s
  | FunCall { f; args; dst } ->
      Format.fprintf out "%a = %a(%a)" pp_tacky_val dst pp_tacky_val f
        Format.(pp_print_list ~pp_sep:comma_sep pp_tacky_val)
        args
  | Phi { dst; sources } ->
      Format.fprintf out "%a = phi(%a)" pp_tacky_val dst
        Format.(
          pp_print_list ~pp_sep:comma_sep (fun out (l, v) ->
              Format.fprintf out "%a from %s" pp_tacky_val v l))
        sources

let pp_function_definition global name params out body =
  Format.pp_open_vbox out 0;
  if global then Format.pp_print_string out "global ";
  Format.fprintf out "%s(%a):" name
    Format.(pp_print_list ~pp_sep:comma_sep pp_print_string)
    params;
  Format.pp_print_break out 0 4;
  Format.pp_open_vbox out 0;
  Format.pp_print_list pp_instruction out body;
  Format.pp_close_box out ();
  Format.pp_close_box out ()

let pp_tl (ctx : Context.t) out = function
  | Function { global; name; params; body } ->
      pp_function_definition global name params out body
  | StaticVariable { global; name; t; init } ->
      Format.pp_open_vbox out 0;
      if global then Format.pp_print_string out "global ";
      Format.fprintf out "%s %s = " (Types.to_string ctx.types t) name;
      Format.pp_print_list
        ~pp_sep:(fun out () -> Format.pp_print_string out ", ")
        (fun out piece ->
          match piece with
          | Types.InitValue (v, vt) ->
              Format.fprintf out "%Ld:%s" v (Types.to_string ctx.types vt)
          | Types.InitZero n -> Format.fprintf out "zero(%d)" n
          | Types.InitAddr (s, off, _) ->
              if off = 0 then Format.fprintf out "&%s" s
              else Format.fprintf out "&%s%+d" s off)
        out init;
      Format.pp_close_box out ()

let pp_program (ctx : Context.t) out (Program tls) =
  Format.pp_open_vbox out 0;
  Format.pp_print_list
    ~pp_sep:(fun out () ->
      (* print _two_ newlines b/t top levels *)
      Format.pp_print_cut out ();
      Format.pp_print_cut out ())
    (pp_tl ctx) out tls;
  Format.pp_close_box out ();
  Format.pp_print_newline out () (* flush *)

let debug_print_tacky (ctx : Context.t) src_filename tacky_prog =
  if ctx.settings.debug then (
    let tacky_file = Filename.chop_extension src_filename ^ ".debug.tacky" in
    let chan = open_out tacky_file in
    let formatter = Format.formatter_of_out_channel chan in
    pp_program ctx formatter tacky_prog;
    close_out chan)

let debug_print_cfg (ctx : Context.t) src_filename (Program tls) =
  if ctx.settings.debug then (
    let cfg_file = Filename.chop_extension src_filename ^ ".debug.cfg" in
    let chan = open_out cfg_file in
    List.iter
      (function
        | Function { name; body; _ } ->
            Printf.fprintf chan "function %s:\n%s\n" name
              (Cfg.dump (Cfg.build body))
        | StaticVariable _ -> ())
      tls;
    close_out chan)
