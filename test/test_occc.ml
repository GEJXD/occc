(* Tests for occc.
   - Differential tests: compile each C program with occc (in four modes:
     O0/O1 x register-allocation/stack) and with gcc -O0, run both, and
     compare stdout and exit status.
   - Unit tests for the lexer, constant evaluator, TACKY optimizer, and
     semantic-analysis diagnostics. *)

open Occc
open OUnit2

(* ---------- subprocess helpers ---------- *)

let run_capture cmd args =
  let argv = Array.of_list (cmd :: args) in
  let ic, oc, ec = Unix.open_process_args_full cmd argv (Unix.environment ()) in
  let out = In_channel.input_all ic in
  let status = Unix.close_process_full (ic, oc, ec) in
  let code =
    match status with
    | Unix.WEXITED n -> n
    | Unix.WSIGNALED n -> 128 + n
    | Unix.WSTOPPED n -> 128 + n
  in
  (out, code)

let with_temp_dir f =
  let dir = Filename.temp_file "occc_test" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  Fun.protect
    ~finally:(fun () ->
      Array.iter
        (fun name -> try Sys.remove (Filename.concat dir name) with _ -> ())
        (Sys.readdir dir);
      try Unix.rmdir dir with _ -> ())
    (fun () -> f dir)

(* ---------- differential compilation ---------- *)

let modes = [ (0, true); (0, false); (1, true); (1, false) ]

let mode_name (opt, regalloc) =
  Printf.sprintf "O%d/%s" opt (if regalloc then "regs" else "stack")

(* Compile [src] with occc in the given mode; return the executable path. *)
let occc_exe src (opt, regalloc) =
  Symbols.reset ();
  Unique_ids.reset ();
  Settings.platform := Settings.Linux;
  Settings.debug := false;
  Settings.opt_level := opt;
  Settings.regalloc := regalloc;
  Compile.compile Settings.Executable src;
  let asm = Filename.chop_extension src ^ ".s" in
  let exe = Filename.chop_extension src ^ ".occc.exe" in
  let _, code = run_capture "gcc" [ asm; "-o"; exe ] in
  if code <> 0 then failwith "gcc failed to assemble occc output";
  exe

let gcc_exe src =
  let exe = Filename.chop_extension src ^ ".gcc.exe" in
  let _, code = run_capture "gcc" [ "-O0"; "-w"; src; "-o"; exe ] in
  if code <> 0 then failwith "gcc failed to compile reference";
  exe

let differential_test (name, source) =
  name >:: fun _ ->
  with_temp_dir (fun dir ->
      let src = Filename.concat dir (name ^ ".c") in
      Out_channel.with_open_text src (fun oc -> output_string oc source);
      let ref_exe = gcc_exe src in
      let expected = run_capture ref_exe [] in
      List.iter
        (fun mode ->
          let exe = occc_exe src mode in
          let actual = run_capture exe [] in
          assert_equal
            ~msg:(Printf.sprintf "%s [%s]" name (mode_name mode))
            ~printer:(fun (o, c) -> Printf.sprintf "exit=%d out=%S" c o)
            expected actual)
        modes)

(* ---------- shared printing prelude (within the supported C subset) ---------- *)

let prelude =
  {|
int putchar(int c);
int print_int_negative(int x) {
    int last_digit;
    int ret;
    if (x > -10) {
        last_digit = -(x % 10);
        return putchar(last_digit + 48);
    }
    ret = print_int_negative(x / 10);
    last_digit = -(x % 10);
    putchar(last_digit + 48);
    return ret;
}
int print_int(int x) {
    if (x < 0) {
        putchar(45);
        return print_int_negative(x);
    } else {
        return print_int_negative(-x);
    }
}
int nl(void) { return putchar(10); }
|}

let prog body = prelude ^ "\nint main(void) {\n" ^ body ^ "\n}\n"

(* ---------- differential programs ---------- *)

let programs =
  [
    ( "arith",
      prog
        {|
    print_int(1 + 2 * 3 - 4 / 2);
    print_int((1 + 2) * (3 - 4));
    print_int(17 % 5);
    print_int(-17 % 5);
    print_int(17 % -5);
    print_int(~0);
    print_int(-(-2147483647));
    nl();
    return 0;
|} );
    ( "bitwise",
      prog
        {|
    print_int(0xF0 | 0x0F);
    print_int(0xFF & 0x0F);
    print_int(0xFF ^ 0x0F);
    print_int(1 << 10);
    print_int(-1024 >> 3);
    print_int(0x7FFFFFFF);
    nl();
    return 0;
|} );
    ( "compare_logic",
      prog
        {|
    int x = 0;
    print_int(1 < 2);
    print_int(2 <= 2);
    print_int(3 > 4);
    print_int(4 >= 4);
    print_int(5 == 5);
    print_int(5 != 5);
    print_int(0 && (x = 99));
    print_int(x);
    print_int(1 || (x = 77));
    print_int(x);
    print_int(!0);
    print_int(!5);
    nl();
    return 0;
|} );
    ( "compound",
      prog
        {|
    int x = 100;
    x += 5; print_int(x);
    x -= 3; print_int(x);
    x *= 2; print_int(x);
    x /= 4; print_int(x);
    x %= 7; print_int(x);
    x <<= 3; print_int(x);
    x >>= 1; print_int(x);
    x &= 0xF; print_int(x);
    x |= 0x30; print_int(x);
    x ^= 0xFF; print_int(x);
    nl();
    return 0;
|} );
    ( "incdec",
      prog
        {|
    int x = 5;
    print_int(x++);
    print_int(x);
    print_int(++x);
    print_int(x--);
    print_int(--x);
    print_int(x++ + ++x);
    nl();
    return 0;
|} );
    ( "conditional",
      prog
        {|
    int x = 3;
    print_int(x > 2 ? 10 : 20);
    print_int(x < 2 ? 10 : x == 3 ? 30 : 40);
    print_int(0 ? 1 : 0 ? 2 : 3);
    nl();
    return 0;
|} );
    ( "if_else",
      prog
        {|
    int i;
    for (i = 0; i < 6; i++) {
        if (i % 3 == 0) print_int(i * 10);
        else if (i % 3 == 1) print_int(i * 100);
        else print_int(i * 1000);
    }
    nl();
    return 0;
|} );
    ( "loops",
      prog
        {|
    int i = 0; int s = 0;
    while (i < 10) { s += i; i++; }
    print_int(s);
    int j = 0;
    do { s += j; j++; } while (j < 5);
    print_int(s);
    int k;
    for (k = 0; k < 100; k += 7) { if (k > 50) break; s += k; }
    print_int(s);
    int t = 0;
    for (k = 0; k < 20; k++) { if (k % 2 == 0) continue; t += k; }
    print_int(t);
    nl();
    return 0;
|} );
    ( "nested_loops",
      prog
        {|
    int i; int j; int s = 0;
    for (i = 0; i < 5; i++) {
        for (j = 0; j < 5; j++) {
            if (j == 3) break;
            if (i == 2) continue;
            s += i * j;
        }
    }
    print_int(s);
    nl();
    return 0;
|} );
    ( "recursion",
      prog
        {|
    print_int(fib(15));
    nl();
    return 0;
|}
      ^ "" );
    ( "many_args",
      prog
        {|
    print_int(many(1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16));
    print_int(many(16,15,14,13,12,11,10,9,8,7,6,5,4,3,2,1));
    nl();
    return 0;
|} );
    ( "static_local",
      prog
        {|
    print_int(counter());
    print_int(counter());
    print_int(counter());
    nl();
    return 0;
|} );
    ( "file_scope",
      prog
        {|
    print_int(g_init);
    print_int(g_tentative);
    g_tentative = 42;
    print_int(get_tentative());
    print_int(g_static);
    bump();
    print_int(g_static);
    nl();
    return 0;
|} );
    ( "goto_basic",
      prog
        {|
    int i = 0; int s = 0;
loop:
    if (i >= 5) goto done;
    s += i;
    i++;
    goto loop;
done:
    print_int(s);
    goto forward;
    print_int(999);
forward:
    print_int(7);
    nl();
    return 0;
|} );
    ( "goto_loop",
      prog
        {|
    int i = 0; int s = 0;
    while (i < 10) {
        i++;
        if (i % 2 == 0) goto skip;
        s += i;
skip:
        ;
    }
    print_int(s);
    nl();
    return 0;
|} );
    ( "switch_basic",
      prog
        {|
    int i;
    for (i = 0; i < 6; i++) {
        switch (i) {
        case 0: print_int(100); break;
        case 1: print_int(200); break;
        case 2: print_int(300); break;
        default: print_int(999);
        }
    }
    nl();
    return 0;
|} );
    ( "switch_fallthrough",
      prog
        {|
    int x = 2; int s = 0;
    switch (x) {
    case 1: s += 1;
    case 2: s += 2;
    case 3: s += 4; break;
    case 4: s += 8;
    default: s += 16;
    }
    print_int(s);
    switch (99) {
    case 1: s += 100;
    default: s += 200;
    case 2: s += 300;
    }
    print_int(s);
    nl();
    return 0;
|} );
    ( "switch_nested",
      prog
        {|
    int i; int j; int s = 0;
    for (i = 0; i < 3; i++) {
        switch (i) {
        case 0:
            for (j = 0; j < 3; j++) {
                switch (j) {
                case 1: s += 10; break;
                default: s += 1;
                }
            }
            break;
        case 1: s += 100; break;
        default: s += 1000;
        }
    }
    print_int(s);
    nl();
    return 0;
|} );
    ( "switch_decl",
      prog
        {|
    int x = 1; int s = 0;
    switch (x) {
        int y;
    case 1:
        y = 5;
        s += y;
        break;
    case 2:
        y = 10;
        s += y * 2;
        break;
    }
    print_int(s);
    nl();
    return 0;
|} );
    ( "reg_pressure",
      prog
        {|
    int a=1; int b=2; int c=3; int d=4; int e=5; int f=6;
    int g=7; int h=8; int i=9; int j=10; int k=11; int l=12;
    int s = many(a,b,c,d,e,f,g,h,i,j,k,l,13,14,15,16);
    int t = fib(12);
    int u = a+b+c+d+e+f+g+h+i+j+k+l;
    print_int(s);
    print_int(t);
    print_int(u);
    print_int(s + t + u);
    nl();
    return 0;
|} );
    ( "dead_code",
      prog
        {|
    int x = 5;
    int y = 100;
    y = 200;
    y = 300;
    print_int(y);
    if (0) { print_int(999); }
    if (1) { print_int(1); } else { print_int(888); }
    print_int(x);
    nl();
    return 0;
|} );
    ( "copy_chain",
      prog
        {|
    int a = 7;
    int b = a;
    int c = b;
    int d = c + b + a;
    a = 100;
    print_int(b);
    print_int(c);
    print_int(d);
    print_int(a);
    nl();
    return 0;
|} );
    ( "const_fold",
      prog
        {|
    print_int(2 + 3 * 4);
    print_int((10 - 2) / 4);
    print_int(1 << 4);
    print_int(0xFF & 0x0F);
    print_int(5 > 3 ? 111 : 222);
    nl();
    return 0;
|} );
    ( "global_mutate",
      prog
        {|
    print_int(acc);
    add_to_acc(10);
    add_to_acc(20);
    print_int(acc);
    nl();
    return 0;
|} );
    ( "mutual_recursion",
      prog
        {|
    print_int(is_even(10));
    print_int(is_odd(10));
    print_int(is_even(7));
    print_int(is_odd(7));
    nl();
    return 0;
|} );
    ( "spill_stress",
      prog
        {|
    int a0=1; int a1=2; int a2=3; int a3=4; int a4=5;
    int a5=6; int a6=7; int a7=8; int a8=9; int a9=10;
    int a10=11; int a11=12; int a12=13; int a13=14; int a14=15;
    int a15=16; int a16=17; int a17=18; int a18=19; int a19=20;
    nl();
    int s = a0+a1+a2+a3+a4+a5+a6+a7+a8+a9+a10+a11+a12+a13+a14+a15+a16+a17+a18+a19;
    print_int(s);
    nl();
    return 0;
|} );
    ( "shift_var",
      prog
        {|
    int i; int s = 0;
    for (i = 0; i < 8; i++) { s += (1 << i); }
    print_int(s);
    int x = 1024; int sh = 3;
    print_int(x >> sh);
    print_int(-1024 >> sh);
    int y = 5;
    print_int(y << sh);
    nl();
    return 0;
|} );
    ( "div_mod",
      prog
        {|
    print_int(100 / 7);
    print_int(100 % 7);
    print_int(-100 / 7);
    print_int(-100 % 7);
    print_int(100 / -7);
    print_int(100 % -7);
    int a = 12345; int b = 67;
    print_int(a / b);
    print_int(a % b);
    nl();
    return 0;
|} );
  ]

(* Helper declarations/definitions injected for specific programs. *)
let extra_decls =
  [
    ( "recursion",
      "int fib(int n) { if (n < 2) return n; return fib(n-1) + fib(n-2); }\n" );
    ( "many_args",
      "int many(int a,int b,int c,int d,int e,int f,int g,int h,int i,int j,int k,int l,int m,int n,int o,int p) { return a+b+c+d+e+f+g+h+i+j+k+l+m+n+o+p; }\n"
    );
    ( "reg_pressure",
      "int many(int a,int b,int c,int d,int e,int f,int g,int h,int i,int j,int k,int l,int m,int n,int o,int p) { return a+b+c+d+e+f+g+h+i+j+k+l+m+n+o+p; }\n\
       int fib(int n) { if (n < 2) return n; return fib(n-1) + fib(n-2); }\n" );
    ( "static_local",
      "int counter(void) { static int n = 0; n = n + 1; return n; }\n" );
    ( "file_scope",
      "int g_init = 2 + 3 * 4;\n\
       int g_tentative;\n\
       static int g_static = -5;\n\
       int get_tentative(void) { return g_tentative; }\n\
       int bump(void) { g_static = g_static + 1; return g_static; }\n" );
    ( "global_mutate",
      "int acc = 0;\n\
       int add_to_acc(int x) { acc = acc + x; return acc; }\n" );
    ( "mutual_recursion",
      "int is_odd(int n);\n\
       int is_even(int n) { if (n == 0) return 1; return is_odd(n - 1); }\n\
       int is_odd(int n) { if (n == 0) return 0; return is_even(n - 1); }\n" );
  ]

let programs =
  List.map
    (fun (name, body) ->
      let extra = try List.assoc name extra_decls with Not_found -> "" in
      (name, extra ^ body))
    programs

(* ---------- unit tests ---------- *)

let lex_tokens s = Lexer.lexer s |> List.map (fun t -> t.Tokens.token)

let test_lexer _ =
  assert_equal
    Tokens.[ KWInt; Identifier "x"; EqualSign; Constant 255; Semicolon ]
    (lex_tokens "int x = 0xFF;");
  assert_equal Tokens.[ Constant 8 ] (lex_tokens "010");
  assert_equal Tokens.[ Constant 0 ] (lex_tokens "0");
  assert_equal
    Tokens.[ KWInt; Identifier "y"; EqualSign; Constant 1; Semicolon ]
    (lex_tokens "int y = 1; // comment\n");
  assert_equal
    Tokens.[ Constant 2 ] (lex_tokens "/* block\ncomment */ 2");
  (* locations *)
  let toks = Lexer.lexer ~file:"t.c" "int\n  x;" in
  let x_pos = (List.nth toks 1).Tokens.pos in
  assert_equal ~msg:"line" 2 x_pos.Lexing.pos_lnum;
  assert_equal ~msg:"col" 3 (x_pos.Lexing.pos_cnum - x_pos.Lexing.pos_bol + 1)

let test_lex_errors _ =
  assert_bool "unterminated comment" (
    try ignore (Lexer.lexer "/* nope"); false
    with Lexer.LexError _ -> true);
  assert_bool "bad octal" (
    try ignore (Lexer.lexer "08"); false
    with Lexer.LexError _ -> true)

let test_const_eval _ =
  let e s =
    let src = "int f(void){ return " ^ s ^ "; }" in
    match Parser.parser (Lexer.lexer src) with
    | Ast.Program
        [ Ast.FunDecl { body = Some (Ast.Block [ Ast.S (Ast.Return e) ]); _ } ]
      ->
        Const_eval.eval e
    | _ -> failwith "bad test expr"
  in
  assert_equal (Some 14) (e "2 + 3 * 4");
  assert_equal (Some (-5)) (e "-5");
  assert_equal (Some 1) (e "5 > 3");
  assert_equal (Some 8) (e "1 << 3");
  assert_equal None (e "1 / 0");
  assert_equal (Some 3) (e "0 ? 1 : 3")

let test_fold _ =
  let open Tacky in
  let body =
    [
      Binary { op = Add; src1 = Constant 2; src2 = Constant 3; dst = Var "t" };
      Copy { src = Var "t"; dst = Var "x" };
      Return (Var "x");
    ]
  in
  let folded = Tacky_opt.fold_constants body in
  assert_equal
    [ Copy { src = Constant 5; dst = Var "t" };
      Copy { src = Var "t"; dst = Var "x" };
      Return (Var "x") ]
    folded;
  let optimized = Tacky_opt.optimize_body body in
  assert_equal [ Return (Constant 5) ] optimized

let test_unreachable _ =
  let open Tacky in
  let body =
    [
      Jump "L";
      Copy { src = Constant 2; dst = Var "dead" };
      Label "L";
      Copy { src = Constant 3; dst = Var "live" };
      Return (Var "live");
    ]
  in
  assert_equal
    [ Copy { src = Constant 3; dst = Var "live" }; Return (Var "live") ]
    (Tacky_opt.eliminate_unreachable body)

let test_semantic_errors _ =
  let validate src =
    Symbols.reset ();
    Unique_ids.reset ();
    let ast = Parser.parser (Lexer.lexer src) in
    let resolved = Resolve.resolve ast in
    let labeled = Label_loops.label_loops resolved in
    Typecheck.typecheck labeled
  in
  assert_bool "undefined label" (
    try validate "int main(void){ goto nope; return 0; }"; false
    with Failure _ -> true);
  assert_bool "duplicate case" (
    try
      validate
        "int main(void){ switch(1){ case 1: break; case 1: break; } return 0; }";
      false
    with Failure _ -> true);
  assert_bool "break outside loop" (
    try validate "int main(void){ break; return 0; }"; false
    with Failure _ -> true);
  assert_bool "case outside switch" (
    try validate "int main(void){ case 1: return 0; }"; false
    with Failure _ -> true)

(* ---------- suite ---------- *)

let () =
  run_test_tt_main
    ("occc"
    >::: [
           "differential" >::: List.map differential_test programs;
           "lexer" >:: test_lexer;
           "lex_errors" >:: test_lex_errors;
           "const_eval" >:: test_const_eval;
           "fold" >:: test_fold;
           "unreachable" >:: test_unreachable;
           "semantic_errors" >:: test_semantic_errors;
         ])