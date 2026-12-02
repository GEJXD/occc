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
  let settings =
    { Settings.platform = Settings.Linux; debug = false; opt_level = opt; regalloc; ssa = false }
  in
  Compile.compile ~settings Settings.Executable src;
  let asm = Filename.chop_extension src ^ ".s" in
  let exe = Filename.chop_extension src ^ ".occc.exe" in
  let _, code = run_capture "gcc" [ asm; "-o"; exe ] in
  if code <> 0 then failwith "gcc failed to assemble occc output";
  exe

let gcc_exe src =
  let exe = Filename.chop_extension src ^ ".gcc.exe" in
  (* occc provides the stdint names built-in; the reference needs the header.
     Force-include it so test sources can use the names without #include
     (which occc's preprocessor would expand into unsupported typedefs). *)
  let _, code =
    run_capture "gcc" [ "-O0"; "-w"; "-include"; "stdint.h"; src; "-o"; exe ]
  in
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

(* SSA round-trip: construct phi nodes, lower them, then compile and compare
   against gcc — proves construction + destruction preserve semantics. *)
let ssa_exe src =
  let settings =
    { Settings.platform = Settings.Linux; debug = false; opt_level = 1;
      regalloc = true; ssa = true }
  in
  Compile.compile ~settings Settings.Executable src;
  let asm = Filename.chop_extension src ^ ".s" in
  let exe = Filename.chop_extension src ^ ".ssa.exe" in
  let _, code = run_capture "gcc" [ asm; "-o"; exe ] in
  if code <> 0 then failwith "gcc failed to assemble SSA output";
  exe

let ssa_test (name, source) =
  name >:: fun _ ->
  with_temp_dir (fun dir ->
      let src = Filename.concat dir (name ^ ".c") in
      Out_channel.with_open_text src (fun oc -> output_string oc source);
      let ref_exe = gcc_exe src in
      let expected = run_capture ref_exe [] in
      let exe = ssa_exe src in
      let actual = run_capture exe [] in
      assert_equal
        ~msg:(Printf.sprintf "%s [ssa]" name)
        ~printer:(fun (o, c) -> Printf.sprintf "exit=%d out=%S" c o)
        expected actual)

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

(* printing helpers for the wide integer types *)
let wide_helpers =
  {|
int print_ulong(unsigned long x) {
    if (x >= 10UL) print_ulong(x / 10UL);
    return putchar((int)(x % 10UL) + 48);
}
int print_long(long x) {
    unsigned long m;
    if (x < 0L) {
        putchar(45);
        m = (unsigned long)(-(x + 1L)) + 1UL;
    } else {
        m = (unsigned long)x;
    }
    return print_ulong(m);
}
|}

let wide_prog body =
  prelude ^ wide_helpers ^ "\nint main(void) {\n" ^ body ^ "\n}\n"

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
    ( "long_arith",
      wide_prog
        {|
    long a = 4294967296L;
    long b = -1234567890123L;
    print_long(a + b);
    print_long(a * 3L);
    print_long(b / 7L);
    print_long(b % 7L);
    print_long(a << 3);
    print_long(b >> 5);
    print_long(-9223372036854775807L - 1L);
    print_long(9223372036854775807L);
    print_int(a > b);
    print_int(b < -1234567890122L);
    nl();
    return 0;
|} );
    ( "unsigned_arith",
      wide_prog
        {|
    unsigned int u = 4294967295U;
    unsigned long ul = 18446744073709551615UL;
    print_int((int)(u / 2U));
    print_int((int)(u % 7U));
    print_int((int)(u >> 1));
    print_ulong(ul / 3UL);
    print_ulong(ul % 1000000007UL);
    print_ulong(ul >> 32);
    print_int(-1 < 1U);
    print_int(-1L < 1UL);
    print_int(1U > 0);
    print_int(0xFFFFFFFFFFFFFFFFUL == 18446744073709551615UL);
    print_int(~0U == 4294967295U);
    nl();
    return 0;
|} );
    ( "conversions",
      wide_prog
        {|
    int i = -1;
    unsigned int u = i;
    long l = u;
    unsigned long ul = l;
    char c = 300;
    signed char sc = -128;
    unsigned char uc = 255;
    print_int((int)u);
    print_long(l);
    print_ulong(ul);
    print_int(c);
    print_int(sc - 1);
    print_int(uc + 1);
    print_int((int)(long)uc);
    i = l = uc = 66;
    print_int(i); print_int((int)l); print_int(uc);
    long big = 4294967296L;
    print_int((int)big);
    print_int((char)big);
    print_int(1 ? 2L : 3);
    print_long(1 ? 2 : 3L);
    print_int('a');
    nl();
    return 0;
|} );
    ( "char_ops",
      wide_prog
        {|
    char c = 'A';
    unsigned char uc = '\xff';
    signed char sc = '\x80';
    print_int(c);
    print_int(uc);
    print_int(sc);
    print_int(c + 32);
    print_int('z' - 'a');
    print_int(!c);
    print_int(c == 65);
    print_int(uc > sc);
    c++;
    print_int(c);
    uc += 2;
    print_int(uc);
    sc--;
    print_int(sc);
    putchar(c); putchar('\n');
    putchar('\t'); putchar('\\'); putchar('\''); putchar('\n');
    print_int('\0');
    print_int('\101');
    print_int('\x4a');
    nl();
    return 0;
|} );
    ( "mixed_calls",
      wide_prog
        {|
    print_long(mix(1000000000000L, 2UL, 3, 4U, 'a', 255, 7L, 1UL));
    print_ulong(ret_ul(9223372036854775808UL));
    print_int(ret_c('a'));
    print_long(mix(0L, 18446744073709551615UL, 0, 0U, 0, 0, 0L, 0UL));
    print_int(many_chars('a','b','c','d','e','f','g','h'));
    nl();
    return 0;
|} );
    ( "static_wide",
      wide_prog
        {|
    print_long(get_gl());
    print_ulong(get_gu());
    print_int((int)gui);
    print_int(gc);
    print_int(guc);
    print_long(sl);
    print_int(bump_static());
    print_int(bump_static());
    nl();
    return 0;
|} );
    ( "compound_wide",
      wide_prog
        {|
    long l = 1000000000000L;
    l += 5L; print_long(l);
    l -= 1000000000005L; print_long(l);
    l *= 3L; print_long(l);
    l /= 7L; print_long(l);
    l %= 1000L; print_long(l);
    l <<= 20; print_long(l);
    l >>= 10; print_long(l);
    unsigned long ul = 18446744073709551615UL;
    ul /= 10UL; print_ulong(ul);
    ul %= 1000000007UL; print_ulong(ul);
    ul >>= 4; print_ulong(ul);
    int i = 5;
    i += 4294967296L; print_int(i);
    unsigned int u = 10U;
    u -= 20U; print_int((int)u);
    char c = 'a';
    c += 3; print_int(c);
    nl();
    return 0;
|} );
    ( "switch_wide",
      wide_prog
        {|
    long l = 4294967296L;
    switch (l) { case 4294967296L: print_int(1); break; default: print_int(0); }
    unsigned int u = 4294967295U;
    switch (u) { case 4294967295U: print_int(2); break; default: print_int(0); }
    char c = 'b';
    switch (c) { case 'a': print_int(0); break; case 'b': print_int(3); break; default: print_int(0); }
    switch (l) { case 1L: print_int(0); case 4294967296L: print_int(4); case 4294967297L: print_int(5); break; default: print_int(0); }
    nl();
    return 0;
|} );
    ( "incdec_wide",
      wide_prog
        {|
    long l = 9223372036854775807L;
    print_long(l++);
    print_long(l);
    print_long(++l);
    print_long(l--);
    print_long(--l);
    unsigned long ul = 0UL;
    print_ulong(ul--);
    print_ulong(ul);
    char c = 127;
    print_int(c++);
    print_int(c);
    nl();
    return 0;
|} );
    ( "fixed_width",
      wide_prog
        {|
    int8_t i8 = -128;
    uint8_t u8 = 255;
    int16_t i16 = -32768;
    uint16_t u16 = 65535;
    int32_t i32 = -2147483647 - 1;
    uint32_t u32 = 4294967295U;
    int64_t i64 = -9223372036854775807L - 1L;
    uint64_t u64 = 18446744073709551615UL;
    print_int(i8); print_int(u8);
    print_int(i16); print_int(u16);
    print_int(i32 / 2); print_int((int)u32);
    print_long(i64); print_ulong(u64);
    i8 -= 1; print_int(i8);
    u8 += 1; print_int(u8);
    i16 -= 1; print_int(i16);
    u16 += 1; print_int(u16);
    short s = 30000;
    print_int(s + s);
    unsigned short us = 60000;
    print_int(us + us);
    print_int(s >> 2);
    print_int(us >> 2);
    print_int((int16_t)(s + s));
    int64_t big = 4294967296L;
    print_int((int16_t)big);
    print_int((uint8_t)big);
    print_int((int32_t)big);
    print_long((int64_t)u16);
    print_ulong((uint64_t)i16);
    print_int(add16(i16, 1));
    print_long(id64(i64));
    print_int(many_short(1,2,3,4,5,6,7,8));
    print_int(get_static16());
    nl();
    return 0;
|} );
    ( "ptr_basic",
      prog
        {|
    int x = 10; int y = 20;
    int *p = &x;
    *p = 42;
    print_int(x);
    swap(&x, &y);
    print_int(x); print_int(y);
    int **pp = &p;
    **pp = 7;
    print_int(x);
    print_int(*p);
    *p = x + 1;
    print_int(x);
    int *q = &y;
    print_int(p == q);
    print_int(p != q);
    print_int(p == &x);
    int *n = 0;
    print_int(n == 0);
    print_int(n != p);
    n = p;
    print_int(*n);
    nl();
    return 0;
|} );
    ( "ptr_arith",
      wide_prog
        {|
    int x = 11;
    int *p = &x;
    p += 1;
    p -= 1;
    print_int(*p);
    print_int((int)((&x + 1) - &x));
    print_int((int)(&x - &x));
    int n = 3;
    int *r = p + n;
    r = r - n;
    print_int(*r);
    print_int((int)(r - p));
    long l = 1234567890123L;
    long *lp = &l;
    lp += 2; lp -= 2;
    print_long(*lp);
    print_int((int)((&l + 1) - &l));
    char c = 'z';
    char *cp = &c;
    cp += 1; cp -= 1;
    putchar(*cp); putchar(10);
    char *bx = (char *)&x;
    bx = bx + 4;
    print_int((int)(bx - (char *)&x));
    print_int((int)((char *)&l + 8 - (char *)&l));
    p++;
    print_int((int)(p - &x));
    p--;
    print_int(*p);
    ++p; --p;
    print_int(*p);
    print_int(*p++);
    print_int((int)(p - &x));
    p--;
    nl();
    return 0;
|} );
    ( "ptr_calls",
      wide_prog
        {|
    print_int(deref_add(&x, 5));
    print_int(*inc_ptr(&x));
    print_long(sum_longs(&a, &b, &c, &d, &e, &f, &g, &h));
    int *q = get_ptr();
    print_int(*q);
    void_test();
    print_int(x);
    nl();
    return 0;
|} );
    ( "ptr_alias",
      prog
        {|
    int x = 1;
    int *p = &x;
    int a = x;
    *p = 2;
    print_int(a);
    print_int(x);
    int y = 5;
    int *q = &y;
    y = 6;
    print_int(*q);
    *q = 7;
    print_int(y);
    print_int(gs);
    int t = gs;
    static_test();
    print_int(t);
    print_int(gs);
    int z = 10;
    int *r = &z;
    z = 20;
    print_int(*r);
    nl();
    return 0;
|} );
    ( "void_sizeof",
      prog
        {|
    print_int((int)sizeof(char));
    print_int((int)sizeof(short));
    print_int((int)sizeof(int));
    print_int((int)sizeof(long));
    print_int((int)sizeof(unsigned long));
    print_int((int)sizeof(int *));
    print_int((int)sizeof(char *));
    int x = 5;
    print_int((int)sizeof(x));
    print_int((int)sizeof(x + 1));
    print_int((int)sizeof('a'));
    print_int((int)sizeof(1L));
    print_int((int)sizeof(&x));
    print_int(+x);
    print_int(+(x - 10));
    switch (sizeof(int)) { case 4: print_int(1); break; default: print_int(0); }
    print_int(static_size);
    void_fn();
    no_ret();
    print_int(x);
    nl();
    return 0;
|} );
    ( "array_basic",
      prog
        {|
    int a[5] = {10, 20, 30, 40, 50};
    int s = 0;
    for (int i = 0; i < 5; i++) s += a[i];
    print_int(s);
    a[2] = 99;
    print_int(a[2]);
    print_int((int)sizeof(a));
    int b[] = {1, 2, 3, 4};
    print_int((int)sizeof(b));
    print_int(b[3]);
    int z[3] = {1};
    print_int(z[0]); print_int(z[1]); print_int(z[2]);
    nl();
    return 0;
|} );
    ( "array_2d",
      prog
        {|
    int m[2][3] = {{1,2,3},{4,5,6}};
    print_int(m[1][2]);
    print_int(m[0][0] + m[1][1]);
    int flat[2][3] = {1,2,3,4,5,6};
    print_int(flat[1][0]);
    print_int((int)sizeof(m));
    int sum = 0;
    for (int i = 0; i < 2; i++)
        for (int j = 0; j < 3; j++)
            sum += m[i][j];
    print_int(sum);
    nl();
    return 0;
|} );
    ( "array_decay",
      prog
        {|
    int a[4] = {5, 6, 7, 8};
    print_int(sum_arr(a, 4));
    print_int(sum_arr(&a[1], 3));
    int *p = a;
    print_int(*(p + 2));
    print_int((int)(&a[3] - &a[0]));
    print_int((int)(p - a));
    nl();
    return 0;
|} );
    ( "string_literal",
      prog
        {|
    char *s = "hello";
    print_int(s[1]);
    print_int(s[4]);
    char arr[] = "abc";
    print_int((int)sizeof(arr));
    print_int(arr[2]);
    char *cat = "ab" "cd";
    print_int(cat[3]);
    char esc[] = "a\nb\tc";
    print_int(esc[1]); print_int(esc[3]);
    print_int(str_len("hello"));
    nl();
    return 0;
|} );
    ( "struct_basic",
      prog
        {|
    struct P { int x; int y; };
    struct P p = {3, 4};
    print_int(p.x + p.y);
    struct P q = p;
    q.x = 100;
    print_int(p.x); print_int(q.x);
    print_int((int)sizeof(struct P));
    struct P r;
    r.x = 1; r.y = 2;
    print_int(r.x + r.y);
    nl();
    return 0;
|} );
    ( "struct_pointer",
      prog
        {|
    struct Inner { int a; int b; };
    struct Outer { struct Inner in; int c; };
    struct Outer o = {{1, 2}, 3};
    struct Outer *po = &o;
    print_int(po->in.a + po->in.b + po->c);
    po->c = 99;
    print_int(o.c);
    print_int((int)sizeof(struct Outer));
    struct Inner *pi = &o.in;
    pi->a = 7;
    print_int(o.in.a);
    nl();
    return 0;
|} );
    ( "struct_array",
      prog
        {|
    struct P { int x; int y; };
    struct P arr[2] = {{1,2},{3,4}};
    print_int(arr[1].x + arr[1].y);
    arr[0].x = 10;
    print_int(arr[0].x);
    struct WithArr { int id; char name[4]; };
    struct WithArr w = {7, "xyz"};
    print_int(w.id); print_int(w.name[1]);
    print_int((int)sizeof(struct WithArr));
    nl();
    return 0;
|} );
    ( "struct_pass",
      wide_prog
        {|
    struct S8 a = mk8(1, 2);
    print_int(use8(a));
    struct S12 b = mk12(1, 2, 3);
    print_int(use12(b));
    struct S16 c = mk16(10L, 20L);
    print_long(use16(c));
    struct S24 d = mk24(100L, 200L, 300L);
    print_long(use24(d));
    print_int(mixed(5, a, 7));
    print_int(mk8(8, 9).b);
    print_int(use8(mk8(3, 4)));
    nl();
    return 0;
|} );
    ( "global_aggregate",
      prog
        {|
    print_int(garr[0] + garr[2]);
    print_int(gmsg[0]);
    print_int(gp[0]); print_int(gp[7]);
    garr[1] = 42;
    print_int(get_garr1());
    print_int(counter_arr());
    print_int(counter_arr());
    print_int(gstruct.x + gstruct.y);
    nl();
    return 0;
|} );
    ( "typedef_basic",
      prog
        {|
    typedef int myint;
    typedef myint *intptr;
    typedef struct Pt { int x; int y; } Point;
    myint a = 5;
    intptr p = &a;
    Point pt = {3, 4};
    print_int(a); print_int(*p); print_int(pt.x + pt.y);
    myint arr[3] = {1, 2, 3};
    print_int(arr[1]);
    print_int((int)sizeof(myint));
    nl();
    return 0;
|} );
    ( "typedef_scope",
      prog
        {|
    typedef int T;
    T a = 1;
    print_int(a);
    { typedef long T; T b = 2; print_int((int)b); }
    T c = 3;
    print_int(c);
    { int T = 4; print_int(T); }
    T d = 5;
    print_int(d);
    nl();
    return 0;
|} );
    ( "enum_basic",
      prog
        {|
    enum Color { RED, GREEN = 5, BLUE };
    enum { TEN = 10, ELEVEN, TWELVE };
    enum Color c = BLUE;
    print_int(c);
    print_int(RED + GREEN + BLUE);
    print_int(TEN + ELEVEN + TWELVE);
    switch (c) {
        case RED: print_int(0); break;
        case BLUE: print_int(2); break;
        default: print_int(9); break;
    }
    int arr[TWELVE];
    arr[11] = 7;
    print_int(arr[11]);
    nl();
    return 0;
|} );
    ( "enum_scope",
      prog
        {|
    enum { VAL = 100 };
    print_int(VAL);
    { int VAL = 5; print_int(VAL); }
    print_int(VAL);
    nl();
    return 0;
|} );
    ( "func_ptr_basic",
      prog
        {|
    int (*u)(int) = &inc;
    print_int(u(3));
    print_int((*u)(4));
    int (*b)(int, int) = &add;
    print_int(b(2, 3));
    int (*noamp)(int) = dbl;
    print_int(noamp(5));
    nl();
    return 0;
|} );
    ( "func_ptr_typedef",
      prog
        {|
    typedef int (*unary)(int);
    unary u = &inc;
    print_int(apply(u, 10));
    unary table[2];
    table[0] = &inc;
    table[1] = &dbl;
    print_int(table[0](7));
    print_int(table[1](7));
    nl();
    return 0;
|} );
    ( "func_ptr_advanced",
      prog
        {|
    print_int(get_op(0)(5));
    print_int(get_op(1)(5));
    struct Holder h;
    h.f = &inc;
    h.tag = 9;
    print_int(h.f(1)); print_int(h.tag);
    unary n = 0;
    if (n == 0) print_int(1);
    unary m = &inc;
    if (m != 0) print_int(2);
    if (m == &inc) print_int(3);
    unary sel = (1 ? &inc : &dbl);
    print_int(sel(4));
    void *vp = (void *)&inc;
    unary back = (unary)vp;
    print_int(back(6));
    print_int((int)sizeof(unary));
    nl();
    return 0;
|} );
    ( "declarator_ptr_array",
      prog
        {|
    int (*p)[3] = &da;
    print_int((*p)[1]);
    int x = 1; int y = 2; int z = 3;
    int *ap[3];
    ap[0] = &x; ap[1] = &y; ap[2] = &z;
    print_int(*ap[0] + *ap[1] + *ap[2]);
    print_int((*p)[0] + (*p)[2]);
    nl();
    return 0;
|} );
    ( "func_ptr_many_args",
      prog
        {|
    int (*fp)(int, int, int, int, int, int, int, int, int, int) = &sum10;
    print_int(fp(1, 2, 3, 4, 5, 6, 7, 8, 9, 10));
    print_int((*fp)(10, 20, 30, 40, 50, 60, 70, 80, 90, 100));
    nl();
    return 0;
|} );
    ( "func_ptr_sret",
      wide_prog
        {|
    struct Big (*fp)(long) = &mkbig;
    struct Big r = fp(10L);
    print_long(r.a + r.b + r.c);
    struct Big q = (*fp)(100L);
    print_long(q.a + q.b + q.c);
    nl();
    return 0;
|} );
    ( "strength_reduce",
      wide_prog
        {|
    int iv[] = {-2147483647 - 1, -2147483647, -1025, -1024, -1023, -7, -1,
                0, 1, 7, 1023, 1024, 1025, 2147483647};
    unsigned uv[] = {0u, 1u, 7u, 1023u, 1024u, 1025u, 2147483648u, 4294967295u};
    long lv[] = {-9223372036854775807L - 1L, -9223372036854775807L, -1025L,
                 -1024L, -1L, 0L, 1L, 1025L, 9223372036854775807L};
    unsigned long ulv[] = {0UL, 1UL, 1025UL, 9223372036854775808UL,
                           18446744073709551615UL};
    long acc = 0;
    for (int i = 0; i < 14; i++) {
        int x = iv[i];
        acc += x / 2 + x % 2 + x / 4 + x % 4 + x / 1024 + x % 1024;
        acc += (x / 4) * 4 + (x / 2) * (-1) + x * 0 + x * 1;
        acc += (x == x) + (x != x) + (x < x) + (x <= x) + (x > x) + (x >= x);
        acc += (5 < x) + (5 >= x) + (-3 == x);
    }
    for (int i = 0; i < 8; i++) {
        unsigned x = uv[i];
        acc += x / 2u + x % 2u + x / 4u + x % 4u + x / 2147483648u + x % 2147483648u;
    }
    for (int i = 0; i < 9; i++) {
        long x = lv[i];
        acc += x / 2L + x % 2L + x / 1024L + x % 1024L + (x / 8L) * 8L + (x / 2L) * (-1L);
    }
    for (int i = 0; i < 5; i++) {
        unsigned long x = ulv[i];
        acc += x / 2UL + x % 2UL + x / 9223372036854775808UL + x % 9223372036854775808UL;
    }
    short sh = -30000;
    acc += sh / 8 + sh % 8;
    char c = -100;
    acc += c / 4 + c % 4;
    int loc = 3;
    int *p = &loc;
    int before = loc;
    *p = 9;
    int after = loc;
    acc += before * 100 + after;
    print_long(acc);
    nl();
    return 0;
|} );
    ( "magic_div",
      wide_prog
        {|
    int iv[] = {-2147483647 - 1, -2147483646, -1025, -7, -1, 0, 1, 7, 1025, 2147483647};
    int ds[] = {3, 5, 7, 9, 10, 11, 13, 100, 1000000007, 2147483647,
                -3, -7, -10, -1000000007, 6, 12, 255};
    unsigned uv[] = {0u, 1u, 7u, 2147483648u, 4294967295u};
    unsigned uds[] = {3u, 5u, 7u, 9u, 10u, 11u, 1000000007u, 4294967295u, 6u, 12u, 255u};
    long lv[] = {-9223372036854775807L - 1L, -9223372036854775806L, -7L, -1L, 0L, 1L, 7L, 9223372036854775807L};
    long lds[] = {3L, 7L, 10L, 1000000007L, -3L, -7L, -1000000007L, 6L, 123456789012345L, 9223372036854775807L};
    unsigned long ulv[] = {0UL, 1UL, 7UL, 9223372036854775808UL, 18446744073709551615UL};
    unsigned long ulds[] = {3UL, 7UL, 10UL, 1000000007UL, 6UL, 123456789012345UL, 18446744073709551615UL};
    unsigned long acc = 0;
    for (int i = 0; i < 10; i++)
        for (int j = 0; j < 17; j++)
            acc += (unsigned long)(iv[i] / ds[j]) + (unsigned long)(iv[i] % ds[j]);
    for (int i = 0; i < 5; i++)
        for (int j = 0; j < 11; j++)
            acc += uv[i] / uds[j] + uv[i] % uds[j];
    for (int i = 0; i < 8; i++)
        for (int j = 0; j < 10; j++)
            acc += (unsigned long)(lv[i] / lds[j]) + (unsigned long)(lv[i] % lds[j]);
    for (int i = 0; i < 5; i++)
        for (int j = 0; j < 7; j++)
            acc += ulv[i] / ulds[j] + ulv[i] % ulds[j];
    print_ulong(acc);
    nl();
    return 0;
|} );
    ( "magic_unsigned_round_down",
      wide_prog
        {|
    unsigned words[] = {6u, 7u, 8u, 4294967294u, 4294967295u};
    unsigned long longs[] = {96UL, 97UL, 98UL, 18446744073709551614UL,
                             18446744073709551615UL};
    for (int i = 0; i < 5; i++) {
        unsigned word = words[i];
        unsigned long value = longs[i];
        print_ulong(word / 7u);
        print_ulong(word % 7u);
        print_ulong(value / 97UL);
        print_ulong(value % 97UL);
        nl();
    }
    return 0;
|} );
    ( "addr_forward",
      wide_prog
        {|
    struct P { long x; long y; };
    struct P a = {1L, 2L};
    struct P b = {3L, 4L};
    struct P *p = &a;
    p->x = p->y + 10L;
    p->y = p->x * 2L;
    struct P c = *p;
    b.x = c.y + p->x;
    long arr[4] = {5L, 6L, 7L, 8L};
    long *q = arr;
    q[2] = q[0] + q[1];
    *(q + 3) = *(q + 2) * 2L;
    int i = 2;
    long *r = &arr[i];
    *r = *r + arr[0];
    print_long(a.x + a.y + b.x + b.y + c.x + c.y + arr[0] + arr[1] + arr[2] + arr[3]);
    nl();
    return 0;
|} );
    ( "inline_static",
      prog
        {|
    print_int(sum_to(8));
    print_int(counter);
    print_int(tick(20));
    print_int(counter);
    nl();
    return 0;
|} );
    ( "inline_address_taken",
      prog
        {|
    print_int(take_addr(4));
    print_int(take_param(7));
    print_int(take_addr(0));
    print_int(take_param(-2));
    print_int(take_through_ptr());
    nl();
    return 0;
|} );
    ( "sra_local",
      wide_prog
        {|
    struct P p; p.x = 3L; p.y = 4L;
    long s = 0;
    for (int i = 0; i < 1000; i++) {
        p.x = p.x + p.y;
        p.y = p.y + 1L;
        struct P q = p;
        s += q.x + q.y;
        p.x = p.x % 1000000007L;
        p.y = p.y % 1000000007L;
    }
    print_long(s);
    nl();
    return 0;
|} );
    ( "tag_scope",
      "struct S { int x; };\n\
       int outer(void) { struct S a = {7}; { struct S { long y; } b = {2}; a.x += (int)b.y; } return a.x + (int)sizeof(struct S); }\n\
       int inner_fwd(void) { struct S; struct S *p; struct S { long y; } q; q.y = 5; p = &q; return (int)sizeof(*p) + (int)p->y; }\n\
       int enum_shadow(void) { enum E { A = 1 }; int v = A; { enum E { A = 9 }; v += A; } return v + A; }\n\
       int main(void) { return outer() == 13 && inner_fwd() == 13 && enum_shadow() == 11 ? 0 : 1; }\n" );
    ( "sizeof_const",
      "int gx;\n\
       int ga[sizeof gx];\n\
       enum { N = sizeof gx };\n\
       int ea[N];\n\
       int ia[] = {1,2,3};\n\
       int ib[sizeof ia];\n\
       char gs[] = \"hi\";\n\
       char gc[sizeof gs];\n\
       int sb[(1 || (1/0))];\n\
       int sc[(0 && (1/0)) + 1];\n\
       int main(void) {\n\
       int lx = 0;\n\
       int la[sizeof lx];\n\
       int v = 4;\n\
       int r;\n\
       switch (v) { case sizeof lx: r = 1; break; default: r = 0; }\n\
       return (int)sizeof ga == 16 && (int)sizeof ea == 16 && (int)sizeof ib == 48 && (int)sizeof gc == 3 && (int)sizeof la == 4 && (int)sizeof sb == 4 && (int)sizeof sc == 4 && r == 1 ? 0 : 1;\n\
       }\n" );
    ( "self_init",
      "int g = sizeof g;\n\
       int arr[3] = {sizeof arr, 1, 2};\n\
       int main(void) {\n\
       int x = sizeof x;\n\
       static int sx = sizeof sx;\n\
       int a[2] = {sizeof a, 0};\n\
       return g == 4 && arr[0] == 12 && x == 4 && sx == 4 && a[0] == 8 ? 0 : 1;\n\
       }\n" );
    ( "extern_array",
      "extern int ea[];\n\
       int ea[3] = {1,2,3};\n\
       int eb[2] = {4,5};\n\
       extern int eb[];\n\
       int main(void) { extern int ea[]; return ea[2] == 3 && eb[1] == 5 ? 0 : 1; }\n" );
    ( "str_exact",
      "char s[3] = \"abc\";\n\
       char t[2] = \"xy\";\n\
       int main(void) { char u[1] = \"z\"; return s[0] == 97 && s[2] == 99 && t[1] == 121 && u[0] == 122 ? 0 : 1; }\n" );
    ( "for_scope",
      "typedef int T;\n\
       int main(void) { int r = 0; for (int T = 0; T < 3; T++) { r += T; } T x = 4; return r == 3 && x == 4 ? 0 : 1; }\n" );
    ( "addr_const",
      "int arr[3] = {1,2,3};\n\
       int *pe = &arr[1];\n\
       int *pa = arr + 2;\n\
       int *pn = &arr[2] - 1;\n\
       struct S { int a; int b; }; struct S s = {7,9}; int *pm = &s.b;\n\
       struct In { int x; int y; }; struct Out { struct In i; int z; };\n\
       struct Out o = {{1,2},3}; int *pi = &o.i.y;\n\
       char *ps = \"abc\" + 1;\n\
       int a2[2] = {5,6}; int b2[2] = {7,8};\n\
       int *tbl[2] = {&a2[1], &b2[0]};\n\
       int main(void) {\n\
       return *pe == 2 && *pa == 3 && *pn == 2 && *pm == 9 && *pi == 2 && ps[0] == 98 && ps[1] == 99 && *tbl[0] == 6 && *tbl[1] == 7 ? 0 : 1;\n\
       }\n" );
    ( "extern_fptr",
      "int putchar(int);\n\
       int (*gp)(int) = &putchar;\n\
       int main(void) { int (*p)(int) = &putchar; p(65); gp(66); putchar(10); return 0; }\n" );
    ( "frame_align",
      "int leaf(int x) { return x + 1; }\n\
       int sink(int a, int b, int c, int d, int e, int f, int g, int h) { return a+b+c+d+e+f+g+h; }\n\
       int mid(int n) {\n\
       int a=n+1; int b=n+2; int c=n+3; int d=n+4; int e=n+5; int f=n+6; int g=n+7; int h=n+8;\n\
       int *p = &a; *p += leaf(n);\n\
       int s = sink(a,b,c,d,e,f,g,h);\n\
       return s + leaf(*p) + b+c+d+e+f+g+h;\n\
       }\n\
       int main(void) { return mid(10) == 255 ? 0 : 1; }\n" );
    ( "comma_decl",
      "int putchar(int);\n\
       int g_a, g_b;\n\
       int f(void), g(void);\n\
       typedef int A, B;\n\
       struct S { int x, y; long z, w; };\n\
       int f(void) { return 1; }\n\
       int g(void) { return 2; }\n\
       int main(void) {\n\
       int a = 1, b = 2, c;\n\
       c = a + b;\n\
       int *p, q;\n\
       q = 5; p = &q;\n\
       int arr[3], n;\n\
       n = 3; arr[0] = 10; arr[1] = 20; arr[2] = 30;\n\
       A x = 7; B y = 8;\n\
       struct S s; s.x = 1; s.y = 2; s.z = 3; s.w = 4;\n\
       int sum = 0;\n\
       for (int i = 0, j = 10; i < j; i++) sum += 1;\n\
       g_a = f(); g_b = g();\n\
       return c + *p + arr[2] + x + y + s.x + s.y + (int)s.z + (int)s.w + sum + g_a + g_b == 76 ? 0 : 1;\n\
       }\n" );
    ( "comma_op",
      "int putchar(int);\n\
       int main(void) {\n\
       int i, j, sum = 0;\n\
       for (i = 0, j = 10; i < j; i++, j--) sum += i + j;\n\
       int a = (1, 2, 3);\n\
       int b = (a++, a + 10);\n\
       int c = 0;\n\
       c = (c = 5, c + 1);\n\
       int arr[2] = { (1, 2), (3, 4) };\n\
       return sum + a + b + c + arr[0] + arr[1] == 80 ? 0 : 1;\n\
       }\n" );
    ( "long_long",
      "int putchar(int);\n\
       long long ga = 5000000000LL;\n\
       unsigned long long gb = 18446744073709551615ULL;\n\
       int main(void) {\n\
       long long a = ga * 3LL;\n\
       long long c = a / 7LL;\n\
       long long d = a % 7LL;\n\
       unsigned long long e = gb / 2ULL;\n\
       long long f = (long long)e;\n\
       long long g = -9223372036854775807LL - 1LL;\n\
       int ok = (a == 15000000000LL) && (c * 7LL + d == a)\n\
       && (f == 9223372036854775807LL) && (g < 0LL)\n\
       && (gb == 18446744073709551615ULL);\n\
       long long h = 1LL << 40;\n\
       unsigned long long i = 1ULL << 63;\n\
       ok = ok && (h == 1099511627776LL) && (i == 9223372036854775808ULL);\n\
       return ok ? 0 : 1;\n\
       }\n" );
    ( "conv_fold",
      "int putchar(int);\n\
       int main(void) {\n\
       int x = 123456;\n\
       long y = x;\n\
       int z = y;\n\
       unsigned int ux = 4000000000U;\n\
       unsigned long uy = ux;\n\
       unsigned int uz = uy;\n\
       long a = (long)x * 3L;\n\
       int b = a;\n\
       char c = 65;\n\
       int d = c;\n\
       long e = d;\n\
       int f = e;\n\
       return (z == 123456) && (uz == 4000000000U) && (b == 370368) && (f == 65) ? 0 : 1;\n\
       }\n" );
    ( "licm_nested",
      prog
        {|
    int n = 5, m = 3, s = 0;
    for (int i = 0; i < n * m; i++)
      for (int j = 0; j < 4; j++)
        s += i * j;
    print_int(s); nl();
    return 0;
|} );
    ( "licm_reset",
      prog
        {|
    int s = 0;
    for (int i = 0; i < 6; i++) {
      int t = 0;
      for (int j = 0; j < i; j++) t += j;
      s += t;
    }
    print_int(s); nl();
    return 0;
|} );
    ( "licm_zero_iter",
      prog
        {|
    int x = 7;
    for (int i = 0; i < 0; i++) x = 99;
    print_int(x); nl();
    return 0;
|} );
    ( "licm_while",
      prog
        {|
    int s = 0, n = 4;
    while (n > 0) { s += n * n; n--; }
    print_int(s); nl();
    return 0;
|} );
    ( "licm_invariant_load",
      prog
        {|
    int a[1]; a[0] = 9;
    int s = 0;
    for (int i = 0; i < 5; i++) s += a[0];
    print_int(s); nl();
    return 0;
|} );
    ( "iv_sum",
      prog
        {|
    int a[5]; a[0]=1;a[1]=2;a[2]=3;a[3]=4;a[4]=5;
    int s = 0;
    for (int i = 0; i < 5; i++) s += a[i];
    print_int(s); nl();
    return 0;
|} );
    ( "iv_decr",
      prog
        {|
    int a[5]; a[0]=1;a[1]=2;a[2]=3;a[3]=4;a[4]=5;
    int s = 0;
    for (int i = 4; i >= 0; i--) s += a[i];
    print_int(s); nl();
    return 0;
|} );
    ( "iv_nonzero_start",
      prog
        {|
    int a[8]; int s = 0;
    for (int i = 0; i < 8; i++) a[i] = i;
    for (int i = 7; i >= 2; i--) s += a[i];
    print_int(s); nl();
    return 0;
|} );
    ( "iv_struct",
      prog
        {|
    struct P { int x; int y; };
    struct P a[4]; int s = 0;
    for (int i = 0; i < 4; i++) { a[i].x = i; a[i].y = 2*i; }
    for (int i = 0; i < 4; i++) s += a[i].x + a[i].y;
    print_int(s); nl();
    return 0;
|} );
    ( "iv_two_arrays",
      prog
        {|
    int a[4]; int b[4]; int s = 0;
    for (int i = 0; i < 4; i++) { a[i] = i; b[i] = 10*i; }
    for (int i = 0; i < 4; i++) s += a[i] + b[i];
    print_int(s); nl();
    return 0;
|} );
    ( "iv_nested_array",
      prog
        {|
    int a[3][3]; int s = 0;
    for (int i = 0; i < 3; i++)
      for (int j = 0; j < 3; j++) a[i][j] = i + j;
    for (int i = 0; i < 3; i++)
      for (int j = 0; j < 3; j++) s += a[i][j];
    print_int(s); nl();
    return 0;
|} );
  ]

(* Helper declarations/definitions injected for specific programs. *)
let extra_decls =
  [
    ( "sra_local", "struct P { long x; long y; };\n" );
    ( "inline_static",
      "static int counter = 0;\n\
       int tick(int x) { counter = counter + 1; if (x > 10) return x * 2; return x + counter; }\n\
       int sum_to(int n) { int s = 0; for (int i = 0; i < n; i++) s += tick(i); return s; }\n" );
    ( "inline_address_taken",
      "int take_addr(int u) { int m = 5; int *ip = &m; *ip += u; return m; }\n\
       int take_param(int x) { int *p = &x; *p += 3; return x; }\n\
       int take_through_ptr(void) { int a = 1; int b = 2; int *p = &a; int **pp = &p; **pp = 10; p = &b; *p = 20; return a + b; }\n" );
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
    ( "mixed_calls",
      "long mix(long a, unsigned long b, int c, unsigned int d, char e, unsigned char f, long g, unsigned long h) {\n\
      \    return a + (long)b + c + (long)d + e + f + g + (long)h;\n\
       }\n\
       unsigned long ret_ul(unsigned long x) { return x * 2UL; }\n\
       char ret_c(char c) { return c + 1; }\n\
       int many_chars(char a, char b, char c, char d, char e, char f, char g, char h) {\n\
      \    return a + b + c + d + e + f + g + h;\n\
       }\n" );
    ( "static_wide",
      "long gl = -9223372036854775807L - 1L;\n\
       unsigned long gu = 18446744073709551615UL;\n\
       unsigned int gui = 4294967295U;\n\
       char gc = 'Z';\n\
       unsigned char guc = 255;\n\
       static long sl = 1L << 40;\n\
       long get_gl(void) { return gl; }\n\
       unsigned long get_gu(void) { return gu; }\n\
       int bump_static(void) { static unsigned long n = 18446744073709551614UL; n = n + 2UL; return (int)n; }\n" );
    ( "fixed_width",
      "int16_t add16(int16_t a, int16_t b) { return a + b; }\n\
       int64_t id64(int64_t x) { return x; }\n\
       int many_short(short a, short b, short c, short d, short e, short f, short g, short h) {\n\
      \    return a+b+c+d+e+f+g+h;\n\
       }\n\
       int get_static16(void) { static uint16_t n = 65535; n = n + 1; return n; }\n" );
    ( "ptr_basic",
      "void swap(int *a, int *b) { int t = *a; *a = *b; *b = t; }\n" );
    ( "ptr_calls",
      "int x = 100;\n\
       long a=1L; long b=2L; long c=3L; long d=4L; long e=5L; long f=6L; long g=7L; long h=8L;\n\
       int deref_add(int *p, int n) { return *p + n; }\n\
       int *inc_ptr(int *p) { *p += 1; return p; }\n\
       long sum_longs(long *a, long *b, long *c, long *d, long *e, long *f, long *g, long *h) {\n\
      \    return *a+*b+*c+*d+*e+*f+*g+*h;\n\
       }\n\
       int *get_ptr(void) { return &x; }\n\
       void void_test(void) { x = 999; return; }\n" );
    ( "ptr_alias",
      "int gs = 0;\n\
       void static_test(void) { int *p = &gs; *p = 42; }\n" );
    ( "void_sizeof",
      "int static_size = sizeof(long);\n\
       void void_fn(void) { return; }\n\
       void no_ret(void) { int z = 1; }\n" );
    ( "array_decay",
      "int sum_arr(int *a, int n) { int s = 0; for (int i = 0; i < n; i++) s += a[i]; return s; }\n" );
    ( "string_literal",
      "int str_len(char *s) { int n = 0; while (s[n]) n++; return n; }\n" );
    ( "struct_pass",
      "struct S8 { int a; int b; };\n\
       struct S12 { int a; int b; int c; };\n\
       struct S16 { long a; long b; };\n\
       struct S24 { long a; long b; long c; };\n\
       struct S8 mk8(int a, int b) { struct S8 r = {a, b}; return r; }\n\
       struct S12 mk12(int a, int b, int c) { struct S12 r = {a, b, c}; return r; }\n\
       struct S16 mk16(long a, long b) { struct S16 r = {a, b}; return r; }\n\
       struct S24 mk24(long a, long b, long c) { struct S24 r = {a, b, c}; return r; }\n\
       int use8(struct S8 p) { return p.a + p.b; }\n\
       int use12(struct S12 p) { return p.a + p.b + p.c; }\n\
       long use16(struct S16 p) { return p.a + p.b; }\n\
       long use24(struct S24 p) { return p.a + p.b + p.c; }\n\
       int mixed(int x, struct S8 p, int y) { return x + p.a + p.b + y; }\n" );
    ( "global_aggregate",
      "int garr[3] = {10, 20, 30};\n\
       char gmsg[] = \"global\";\n\
       char *gp = \"global_ptr\";\n\
       struct GS { int x; int y; };\n\
       struct GS gstruct = {5, 6};\n\
       int get_garr1(void) { return garr[1]; }\n\
       int counter_arr(void) { static int acc[2] = {1, 2}; acc[0] += acc[1]; return acc[0]; }\n" );
    ( "func_ptr_basic",
      "int inc(int x) { return x + 1; }\n\
       int dbl(int x) { return x * 2; }\n\
       int add(int a, int b) { return a + b; }\n" );
    ( "func_ptr_typedef",
      "int inc(int x) { return x + 1; }\n\
       int dbl(int x) { return x * 2; }\n\
       int apply(int (*f)(int), int x) { return f(x); }\n" );
    ( "func_ptr_advanced",
      "int inc(int x) { return x + 1; }\n\
       int dbl(int x) { return x * 2; }\n\
       typedef int (*unary)(int);\n\
       unary get_op(int w) { if (w == 0) return &inc; return &dbl; }\n\
       struct Holder { unary f; int tag; };\n" );
    ( "declarator_ptr_array",
      "int da[3] = {10, 20, 30};\n" );
    ( "func_ptr_many_args",
      "int sum10(int a, int b, int c, int d, int e, int f, int g, int h, int i, int j) {\n\
      \    return a+b+c+d+e+f+g+h+i+j;\n\
       }\n" );
    ( "func_ptr_sret",
      "struct Big { long a; long b; long c; };\n\
       struct Big mkbig(long x) { struct Big r = {x, x+1, x+2}; return r; }\n" );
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
    Tokens.[ KWInt; Identifier "x"; EqualSign; Constant (255L, Types.Int); Semicolon ]
    (lex_tokens "int x = 0xFF;");
  assert_equal Tokens.[ Constant (8L, Types.Int) ] (lex_tokens "010");
  assert_equal Tokens.[ Constant (0L, Types.Int) ] (lex_tokens "0");
  assert_equal
    Tokens.[ KWInt; Identifier "y"; EqualSign; Constant (1L, Types.Int); Semicolon ]
    (lex_tokens "int y = 1; // comment\n");
  assert_equal
    Tokens.[ Constant (2L, Types.Int) ] (lex_tokens "/* block\ncomment */ 2");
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

let test_lexer_types _ =
  let c s =
    match lex_tokens s with
    | [ Tokens.Constant (v, t) ] -> (v, t)
    | _ -> failwith ("bad constant: " ^ s)
  in
  assert_equal (2147483648L, Types.Long) (c "2147483648");
  assert_equal (4294967295L, Types.UInt) (c "0xFFFFFFFF");
  assert_equal (4294967295L, Types.UInt) (c "4294967295U");
  assert_equal (Int64.min_int, Types.ULong) (c "0x8000000000000000");
  assert_equal (-1L, Types.ULong) (c "18446744073709551615UL");
  assert_equal (-1L, Types.ULong) (c "18446744073709551615lu");
  assert_equal (Int64.max_int, Types.Long) (c "9223372036854775807L");
  assert_equal (10L, Types.ULong) (c "10UL");
  assert_equal (10L, Types.ULong) (c "10LU");
  assert_equal (255L, Types.UInt) (c "0xFFu");
  assert_equal (97L, Types.Int) (c "'a'");
  assert_equal (10L, Types.Int) (c "'\\n'");
  assert_equal (0L, Types.Int) (c "'\\0'");
  assert_equal (65L, Types.Int) (c "'\\x41'");
  assert_equal (65L, Types.Int) (c "'\\101'");
  assert_equal (39L, Types.Int) (c "'\\''");
  let lex_err s =
    try ignore (Lexer.lexer s); false with Lexer.LexError _ -> true
  in
  assert_bool "decimal beyond long" (lex_err "9223372036854775808");
  assert_equal (1L, Types.LLong) (c "1LL");
  assert_equal (1L, Types.ULLong) (c "1ULL");
  assert_bool "triple long suffix" (lex_err "1LLL");
  assert_bool "beyond 64 bits" (lex_err "0x1FFFFFFFFFFFFFFFF");
  assert_bool "empty char" (lex_err "''");
  assert_bool "multi char" (lex_err "'ab'");
  assert_bool "bad suffix" (lex_err "1x");
  assert_equal
    [ Tokens.FixedWidthType ("int32_t", Types.Int) ]
    (lex_tokens "int32_t");
  assert_equal
    [ Tokens.FixedWidthType ("uint64_t", Types.ULong) ]
    (lex_tokens "uint64_t");
  assert_equal [ Tokens.KWShort ] (lex_tokens "short")

let test_const_eval _ =
  let e s =
    let ctx : Context.t = Context.create () in
    let src = "int f(void){ return " ^ s ^ "; }" in
    match Parser.parser ctx (Lexer.lexer src) with
    | Ast.Program
        [
          {
            it =
              Ast.FunDecl
                {
                  body = Some (Ast.Block [ Ast.S { it = Ast.Return (Some e); _ } ]);
                  _;
                };
            _;
          };
        ]
      ->
        Const_eval.eval ctx.types e
    | _ -> failwith "bad test expr"
  in
  assert_equal (Some (14L, Types.Int)) (e "2 + 3 * 4");
  assert_equal (Some (-5L, Types.Int)) (e "-5");
  assert_equal (Some (1L, Types.Int)) (e "5 > 3");
  assert_equal (Some (8L, Types.Int)) (e "1 << 3");
  assert_equal None (e "1 / 0");
  assert_equal (Some (3L, Types.Int)) (e "0 ? 1 : 3");
  assert_equal (Some (2147483647L, Types.UInt)) (e "4294967295U / 2U");
  assert_equal (Some (0L, Types.Int)) (e "-1L < 1UL");
  assert_equal (Some (2147483648L, Types.Long)) (e "2147483647L + 1L");
  assert_equal (Some (98L, Types.Int)) (e "'a' + 1");
  assert_equal (Some (-128L, Types.SChar)) (e "(signed char)128");
  assert_equal (Some (4294967295L, Types.UInt)) (e "(unsigned int)-1");
  assert_equal (Some (4464L, Types.Short)) (e "(int16_t)70000");
  assert_equal (Some (65535L, Types.UShort)) (e "(uint16_t)-1");
  assert_equal (Some (60000L, Types.Int)) (e "(short)30000 + (short)30000")
  ;
  assert_equal (Some (4L, Types.ULong)) (e "sizeof(int)");
  assert_equal (Some (1L, Types.ULong)) (e "sizeof(char)");
  assert_equal (Some (2L, Types.ULong)) (e "sizeof(short)");
  assert_equal (Some (8L, Types.ULong)) (e "sizeof(long)");
  assert_equal (Some (8L, Types.ULong)) (e "sizeof(int*)");
  assert_equal (Some (4L, Types.ULong)) (e "sizeof(2 + 3)");
  assert_equal (Some (0L, Types.Int)) (e "0 && (1 / 0)");
  assert_equal (Some (1L, Types.Int)) (e "1 || (1 / 0)");
  assert_equal (Some (1L, Types.Int)) (e "1 || (1 << 99)");
  assert_equal None (e "1 && (1 / 0)")

let test_fold _ =
  let open Tacky in
  let ctx : Context.t = Context.create () in
  Symbols.add_automatic_var ctx.symbols "t" ~t:Types.Int;
  Symbols.add_automatic_var ctx.symbols "x" ~t:Types.Int;
  let body =
    [
      Binary
        {
          op = Add;
          src1 = Constant (2L, Types.Int);
          src2 = Constant (3L, Types.Int);
          dst = Var "t";
        };
      Copy { src = Var "t"; dst = Var "x" };
      Return (Some (Var "x"));
    ]
  in
  let folded = Tacky_opt.fold_constants ctx body in
  assert_equal
    [ Copy { src = Constant (5L, Types.Int); dst = Var "t" };
      Copy { src = Var "t"; dst = Var "x" };
      Return (Some (Var "x")) ]
    folded;
  let optimized = Tacky_opt.optimize_body ctx body in
  assert_equal [ Return (Some (Constant (5L, Types.Int))) ] optimized

let test_unreachable _ =
  let open Tacky in
  let ctx : Context.t = Context.create () in
  let body =
    [
      Jump "L";
      Copy { src = Constant (2L, Types.Int); dst = Var "dead" };
      Label "L";
      Copy { src = Constant (3L, Types.Int); dst = Var "live" };
      Return (Some (Var "live"));
    ]
  in
  assert_equal
    [ Copy { src = Constant (3L, Types.Int); dst = Var "live" }; Return (Some (Var "live")) ]
    (Tacky_opt.eliminate_unreachable ctx body)

(* ---------- optimizer unit tests ---------- *)

let test_algebra _ =
  let open Tacky in
  let ctx : Context.t = Context.create () in
  Symbols.add_automatic_var ctx.symbols "x" ~t:Types.Int;
  Symbols.add_automatic_var ctx.symbols "u" ~t:Types.UInt;
  Symbols.add_automatic_var ctx.symbols "d" ~t:Types.Int;
  let dst = Var "d" in
  let simp i = Tacky_opt.simplify_algebra ctx [ i ] in
  assert_equal [ Copy { src = Var "x"; dst } ]
    (simp (Binary { op = Add; src1 = Var "x"; src2 = Constant (0L, Types.Int); dst }));
  assert_equal [ Copy { src = Var "x"; dst } ]
    (simp (Binary { op = Multiply; src1 = Var "x"; src2 = Constant (1L, Types.Int); dst }));
  assert_equal [ Copy { src = Constant (0L, Types.Int); dst } ]
    (simp (Binary { op = Multiply; src1 = Var "x"; src2 = Constant (0L, Types.Int); dst }));
  assert_equal [ Copy { src = Constant (0L, Types.Int); dst } ]
    (simp (Binary { op = BitXor; src1 = Var "x"; src2 = Var "x"; dst }));
  assert_equal [ Copy { src = Constant (0L, Types.Int); dst } ]
    (simp (Binary { op = Subtract; src1 = Var "x"; src2 = Var "x"; dst }));
  assert_equal [ Copy { src = Constant (1L, Types.Int); dst } ]
    (simp (Binary { op = Equal; src1 = Var "x"; src2 = Var "x"; dst }));
  assert_equal
    [ Binary { op = ShiftLeft; src1 = Var "x"; src2 = Constant (3L, Types.Int); dst } ]
    (simp (Binary { op = Multiply; src1 = Var "x"; src2 = Constant (8L, Types.Int); dst }));
  assert_equal
    [ Binary { op = ShiftRight; src1 = Var "u"; src2 = Constant (2L, Types.Int); dst } ]
    (simp (Binary { op = Divide; src1 = Var "u"; src2 = Constant (4L, Types.UInt); dst }));
  assert_equal
    [ Binary { op = BitAnd; src1 = Var "u"; src2 = Constant (7L, Types.UInt); dst } ]
    (simp (Binary { op = Mod; src1 = Var "u"; src2 = Constant (8L, Types.UInt); dst }));
  let zero = Constant (0L, Types.UInt) in
  List.iter (fun (op, swapped) ->
    assert_equal
      [ Binary { op = swapped; src1 = Var "u"; src2 = zero; dst } ]
      (simp (Binary { op; src1 = zero; src2 = Var "u"; dst })))
    [ (LessThan, GreaterThan); (LessOrEqual, GreaterOrEqual);
      (GreaterThan, LessThan); (GreaterOrEqual, LessOrEqual) ]

let test_propagation _ =
  let open Tacky in
  let ctx : Context.t = Context.create () in
  List.iter
    (fun n -> Symbols.add_automatic_var ctx.symbols n ~t:Types.Int)
    [ "a"; "b"; "t"; "c"; "d" ];
  assert_equal
    [ Copy { src = Var "a"; dst = Var "b" }; Return (Some (Var "a")) ]
    (Tacky_opt.propagate_copies ctx
       [ Copy { src = Var "a"; dst = Var "b" }; Return (Some (Var "b")) ]);
  assert_equal
    [ Copy { src = Constant (5L, Types.Int); dst = Var "t" };
      Return (Some (Constant (5L, Types.Int))) ]
    (Tacky_opt.propagate_copies ctx
       [ Copy { src = Constant (5L, Types.Int); dst = Var "t" };
         Return (Some (Var "t")) ]);
  (* conflicting definitions at a merge must NOT propagate: b is a on one path
     and d on the other, so the use of b stays unchanged. *)
  let merge =
    [ JumpIfZero (Var "c", "L1");
      Copy { src = Var "a"; dst = Var "b" };
      Jump "L2";
      Label "L1";
      Copy { src = Var "d"; dst = Var "b" };
      Label "L2";
      Return (Some (Var "b")) ]
  in
  assert_equal merge (Tacky_opt.propagate_copies ctx merge)

let test_thread_jumps _ =
  let open Tacky in
  let ctx : Context.t = Context.create () in
  let body =
    [ Jump "L1"; Label "L1"; Jump "L2"; Label "L2";
      Return (Some (Constant (0L, Types.Int))) ]
  in
  assert_equal
    [ Jump "L2"; Label "L1"; Jump "L2"; Label "L2";
      Return (Some (Constant (0L, Types.Int))) ]
    (Tacky_opt.thread_jumps ctx body)

let test_dead_stores _ =
  let open Tacky in
  let ctx : Context.t = Context.create () in
  Symbols.add_automatic_var ctx.symbols "dead" ~t:Types.Int;
  Symbols.add_automatic_var ctx.symbols "live" ~t:Types.Int;
  let body =
    [ Copy { src = Constant (1L, Types.Int); dst = Var "dead" };
      Copy { src = Constant (2L, Types.Int); dst = Var "live" };
      Return (Some (Var "live")) ]
  in
  assert_equal
    [ Copy { src = Constant (2L, Types.Int); dst = Var "live" };
      Return (Some (Var "live")) ]
    (Tacky_opt.eliminate_dead_stores ctx body);
  (* a store to an address-taken variable is observable through the pointer and
     must be preserved even though the variable is never read directly. *)
  let ctx2 : Context.t = Context.create () in
  Symbols.add_automatic_var ctx2.symbols "p" ~t:Types.Int;
  Symbols.add_automatic_var ctx2.symbols "q" ~t:(Types.Pointer Types.Int);
  let body2 =
    [ AddrOf { src = "p"; dst = Var "q" };
      Copy { src = Constant (1L, Types.Int); dst = Var "p" };
      Return (Some (Constant (0L, Types.Int))) ]
  in
  assert_equal body2 (Tacky_opt.eliminate_dead_stores ctx2 body2)

let test_conversion_fold _ =
  let open Tacky in
  let ctx : Context.t = Context.create () in
  Symbols.add_automatic_var ctx.symbols "x" ~t:Types.Int;
  Symbols.add_automatic_var ctx.symbols "t" ~t:Types.Long;
  Symbols.add_automatic_var ctx.symbols "y" ~t:Types.Int;
  assert_equal
    [ SignExtend { src = Var "x"; dst = Var "t" };
      Copy { src = Var "x"; dst = Var "y" } ]
    (Tacky_opt.simplify_algebra ctx
       [ SignExtend { src = Var "x"; dst = Var "t" };
         Truncate { src = Var "t"; dst = Var "y" } ]);
  Symbols.add_automatic_var ctx.symbols "c" ~t:Types.Char;
  Symbols.add_automatic_var ctx.symbols "s" ~t:Types.Short;
  assert_equal
    [ SignExtend { src = Var "c"; dst = Var "s" };
      SignExtend { src = Var "c"; dst = Var "t" } ]
    (Tacky_opt.simplify_algebra ctx
       [ SignExtend { src = Var "c"; dst = Var "s" };
         SignExtend { src = Var "s"; dst = Var "t" } ]);
  Symbols.add_automatic_var ctx.symbols "z" ~t:Types.UInt;
  assert_equal
    [ Copy { src = Var "x"; dst = Var "z" } ]
    (Tacky_opt.simplify_algebra ctx
       [ Truncate { src = Var "x"; dst = Var "z" } ])

(* ---------- semantic: switch-case normalization ---------- *)

let run_semantic src =
  let ctx : Context.t = Context.create () in
  let ast = Parser.parser ctx (Lexer.lexer src) in
  let resolved = Resolve.resolve ctx ast in
  let typed = Typecheck.typecheck ctx resolved in
  Label_loops.label_loops ctx typed

let test_switch_norm _ =
  (* case labels are converted to the switch condition's type: -1 becomes
     4294967295 for an unsigned int condition. *)
  let prog =
    run_semantic
      "int main(void){ unsigned int u = 0; switch(u){ case -1: break; case 0: \
       break; } return 0; }"
  in
  let cases =
    match prog with
    | Ast.Program
        [ { it = Ast.FunDecl { body = Some (Ast.Block items); _ }; _ } ] ->
        List.find_map
          (fun it ->
            match it with
            | Ast.S { it = Ast.Switch sw; _ } -> Some (List.map fst sw.cases)
            | _ -> None)
          items
    | _ -> None
  in
  assert_equal (Some [ 0L; 4294967295L ])
    (Option.map (List.sort Int64.compare) cases)

let validate_unit src =
  let ctx : Context.t = Context.create () in
  let ast = Parser.parser ctx (Lexer.lexer src) in
  let resolved = Resolve.resolve ctx ast in
  let typed =
    try Typecheck.typecheck ctx resolved
    with Types.Incomplete_type msg -> failwith msg
  in
  ignore (Label_loops.label_loops ctx typed)

let test_semantic_errors _ =
  let validate = validate_unit in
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

let test_type_errors _ =
  let validate = validate_unit in
  assert_bool "conflicting variable types" (
    try validate "int x; long x; int main(void){ return 0; }"; false
    with Failure _ -> true);
  assert_bool "conflicting function types" (
    try validate "int f(void); long f(void); int main(void){ return 0; }"; false
    with Failure _ -> true);
  assert_bool "conflicting param types" (
    try validate "int f(int x); int f(long x); int main(void){ return 0; }"; false
    with Failure _ -> true);
  assert_bool "duplicate case after conversion" (
    try
      validate
        "int main(void){ unsigned int u = 0; switch(u){ case -1: break; case 4294967295U: break; } return 0; }";
      false
    with Failure _ -> true);
  let parse_err src =
    try ignore (Parser.parser (Context.create ()) (Lexer.lexer src)); false
    with Parser.ParserError _ -> true
  in
  assert_bool "long long long" (parse_err "long long long x;");
  assert_bool "signed unsigned" (parse_err "unsigned signed int x;");
  assert_bool "char int" (parse_err "char int x;");
  assert_bool "double int" (parse_err "int int x;");
  assert_bool "unsigned int32_t" (parse_err "unsigned int32_t x;");
  assert_bool "int32_t int" (parse_err "int32_t int x;");
  assert_bool "short long" (parse_err "short long x;");
  assert_bool "short short" (parse_err "short short x;")
  ;
  assert_bool "deref non-pointer" (
    try validate "int main(void){ int x = 0; return *x; }"; false
    with Failure _ -> true);
  assert_bool "addr of non-lvalue" (
    try validate "int main(void){ int *p = &5; return 0; }"; false
    with Failure _ -> true);
  assert_bool "return; in non-void" (
    try validate "int main(void){ return; }"; false
    with Failure _ -> true);
  assert_bool "return value in void" (
    try validate "void f(void){ return 1; } int main(void){ return 0; }"; false
    with Failure _ -> true);
  assert_bool "add pointers" (
    try
      validate
        "int main(void){ int x; int *p = &x; int *q = &x; return p + q; }";
      false
    with Failure _ -> true);
  assert_bool "int to pointer" (
    try validate "int main(void){ int *p = 5; return 0; }"; false
    with Failure _ -> true);
  assert_bool "pointer to int" (
    try
      validate "int main(void){ int x = 0; int *p = &x; int y = p; return 0; }";
      false
    with Failure _ -> true);
  assert_bool "void parameter" (
    try validate "void f(void x); int main(void){ return 0; }"; false
    with Failure _ -> true);
  assert_bool "switch on pointer" (
    try
      validate
        "int main(void){ int x; int *p = &x; switch(p){ case 0: break; } return 0; }";
      false
    with Failure _ -> true);
  assert_bool "sizeof void" (
    try validate "int main(void){ return sizeof(void); }"; false
    with Failure _ -> true);
  assert_bool "void variable" (parse_err "void x;");
  assert_bool "void value" (
    try
      validate "void f(void); int main(void){ return f(); }";
      false
    with Failure _ -> true)
  ;
  assert_bool "array assignment" (
    try validate "int main(void){ int a[2]; int b[2]; a = b; return 0; }"; false
    with Failure _ -> true);
  assert_bool "member of non-struct" (
    try validate "int main(void){ int x = 0; return x.foo; }"; false
    with Failure _ -> true);
  assert_bool "unknown member" (
    try validate "struct P { int x; }; int main(void){ struct P p; return p.y; }"; false
    with Failure _ -> true);
  assert_bool "incomplete array" (
    try validate "int main(void){ int a[]; return 0; }"; false
    with Failure _ -> true);
  assert_bool "subscript non-pointer" (
    try validate "int main(void){ int x = 0; return x[0]; }"; false
    with Failure _ -> true);
  assert_bool "negative array size" (parse_err "int a[-1];");
  assert_bool "vla" (parse_err "int main(void){ int n = 3; int a[n]; return 0; }");
  assert_bool "typedef redefinition different type"
    (parse_err "typedef int T; typedef long T; int main(void){ return 0; }");
  assert_bool "typedef redeclared as variable"
    (parse_err "typedef int T; int T; int main(void){ return 0; }");
  assert_bool "enum value out of int range"
    (parse_err "enum { X = 2147483648 }; int main(void){ return 0; }");
  assert_bool "array of functions" (parse_err "int a[3](int); int main(void){ return 0; }");
  assert_bool "function returning array" (parse_err "int f(void)[3]; int main(void){ return 0; }");
  assert_bool "function pointer arithmetic" (
    try validate "int f(int); int main(void){ int (*p)(int) = &f; p = p + 1; return 0; }"; false
    with Failure _ -> true);
  assert_bool "call non-function" (
    try validate "int main(void){ int x = 0; return x(1); }"; false
    with Failure _ -> true);
  assert_bool "incompatible function pointer assignment" (
    try validate "int f(int); long g(long); int main(void){ int (*p)(int) = &g; return 0; }"; false
    with Failure _ -> true);
  assert_bool "function pointer to object pointer implicit" (
    try validate "int f(int); int main(void){ int (*p)(int) = &f; void *v = p; return 0; }"; false
    with Failure _ -> true);
  assert_bool "sizeof function" (
    try validate "int f(void); int main(void){ return sizeof(f); }"; false
    with Failure _ -> true);
  (* incomplete types must be diagnosed, not crash *)
  assert_bool "sizeof incomplete array type" (
    try validate "int main(void){ return (int)sizeof(int[]); }"; false
    with Failure _ -> true);
  assert_bool "sizeof forward struct" (
    try validate "struct S; int main(void){ return (int)sizeof(struct S); }"; false
    with Failure _ -> true);
  assert_bool "incomplete struct variable" (
    try validate "struct S; struct S x; int main(void){ return 0; }"; false
    with Failure _ -> true);
  assert_bool "incomplete local struct" (
    try validate "struct S; int main(void){ struct S x; return 0; }"; false
    with Failure _ -> true);
  assert_bool "incomplete struct parameter" (
    try validate "struct S; int f(struct S p); int main(void){ return 0; }"; false
    with Failure _ -> true);
  assert_bool "incomplete struct return" (
    try validate "struct S; struct S f(void); int main(void){ return 0; }"; false
    with Failure _ -> true);
  assert_bool "switch on struct" (
    try validate "struct S { int x; }; int main(void){ struct S s = {1}; switch (s) { } return 0; }"; false
    with Failure _ -> true);
  assert_bool "struct conditional condition" (
    try validate "struct S { int x; }; int main(void){ struct S s = {1}; return s ? 1 : 2; }"; false
    with Failure _ -> true);
  assert_bool "pointer arithmetic on incomplete struct" (
    try validate "struct S; int main(void){ struct S *p; p = p + 1; return 0; }"; false
    with Failure _ -> true);
  (* tag namespace rules *)
  assert_bool "struct redefinition" (
    parse_err "struct S { int x; }; struct S { long y; }; int main(void){ return 0; }");
  assert_bool "enum redefinition" (
    parse_err "enum E { A }; enum E { B }; int main(void){ return 0; }");
  assert_bool "duplicate struct member" (
    parse_err "struct S { int x; int x; }; int main(void){ return 0; }");
  assert_bool "flexible array member rejected" (
    parse_err "struct S { int n; int a[]; }; int main(void){ return 0; }");
  assert_bool "struct enum tag clash" (
    parse_err "struct S { int x; }; enum S { A }; int main(void){ return 0; }");
  assert_bool "recursive struct by value" (
    parse_err "struct S { struct S x; }; int main(void){ return 0; }")

(* ---------- driver: intermediate files must not clobber user files ---------- *)

let write_file path content =
  Out_channel.with_open_text path (fun oc -> output_string oc content)

let read_file path = In_channel.with_open_text path In_channel.input_all

let test_driver _ =
  let settings =
    {
      Settings.platform = Settings.Linux;
      debug = false;
      opt_level = 0;
      regalloc = true;
      ssa = false;
    }
  in
  let source = "int main(void){ return 0; }\n" in
  (* Executable: sibling .i/.s/.o sentinels survive; no stray intermediates. *)
  with_temp_dir (fun dir ->
      let src = Filename.concat dir "foo.c" in
      write_file src source;
      write_file (Filename.concat dir "foo.i") "USER-I\n";
      write_file (Filename.concat dir "foo.s") "USER-S\n";
      write_file (Filename.concat dir "foo.o") "USER-O\n";
      let exe = Filename.concat dir "prog" in
      Driver.compile_files ~settings Settings.Executable (Some exe) [ src ];
      assert_equal ~msg:"foo.i preserved" "USER-I\n"
        (read_file (Filename.concat dir "foo.i"));
      assert_equal ~msg:"foo.s preserved" "USER-S\n"
        (read_file (Filename.concat dir "foo.s"));
      assert_equal ~msg:"foo.o preserved" "USER-O\n"
        (read_file (Filename.concat dir "foo.o"));
      assert_bool "executable produced" (Sys.file_exists exe);
      let _, code = run_capture exe [] in
      assert_equal ~msg:"executable runs" 0 code;
      let entries = Sys.readdir dir in
      assert_bool "no stray .i next to source"
        (not
           (Array.exists
              (fun n -> n <> "foo.i" && Filename.check_suffix n ".i")
              entries)));
  (* -S with explicit -o writes there and leaves a sibling foo.s alone. *)
  with_temp_dir (fun dir ->
      let src = Filename.concat dir "foo.c" in
      write_file src source;
      write_file (Filename.concat dir "foo.s") "USER-S\n";
      let dst = Filename.concat dir "out.s" in
      Driver.compile_files ~settings Settings.Assembly (Some dst) [ src ];
      assert_bool "out.s produced" (Sys.file_exists dst);
      assert_equal ~msg:"sibling foo.s preserved" "USER-S\n"
        (read_file (Filename.concat dir "foo.s")));
  (* -c produces the object at the default location. *)
  with_temp_dir (fun dir ->
      let src = Filename.concat dir "foo.c" in
      write_file src source;
      Driver.compile_files ~settings Settings.Obj None [ src ];
      assert_bool "foo.o produced"
        (Sys.file_exists (Filename.concat dir "foo.o")))

(* ---------- context: per-compilation isolation ---------- *)

let test_context _ =
  let c1 : Context.t = Context.create () in
  let c2 : Context.t = Context.create () in
  Symbols.add_automatic_var c1.symbols "isolated" ~t:Types.Int;
  assert_bool "symbol visible in its own context"
    (Symbols.get_opt c1.symbols "isolated" <> None);
  assert_bool "independent context has independent tables"
    (Symbols.get_opt c2.symbols "isolated" = None)

(* ---------- CFG: dominators and natural loops ---------- *)

let test_cfg _ =
  let open Tacky in
  let c i = Constant (i, Types.Int) in
  let v s = Var s in
  let copy s d = Copy { src = s; dst = d } in
  let cmp dst = Binary { op = LessThan; src1 = v "i"; src2 = v "n"; dst } in
  (* straight line: one block, no loops *)
  let straight = Cfg.build [ copy (c 1L) (v "x"); Return (Some (v "x")) ] in
  assert_equal ~msg:"straight blocks" 1 (Array.length straight.blocks);
  assert_equal ~msg:"straight idom" [| 0 |] straight.idom;
  assert_equal ~msg:"straight loops" [||] straight.loops;
  assert_equal ~msg:"straight depth" [| 0 |] straight.depth;
  let bypass =
    Cfg.build [ JumpIfZero (v "c", "end"); copy (c 1L) (v "x"); Jump "end";
                Label "end"; Return (Some (c 0L)) ]
  in
  assert_equal ~msg:"reverse postorder visits the bypass predecessor before its join"
    [ 0; 1; 2 ] bypass.rpo;
  (* diamond: merge is dominated by the entry, not by either arm *)
  let diamond =
    Cfg.build
      [ JumpIfZero (v "c", "else");
        copy (v "a") (v "x"); Jump "end";
        Label "else"; copy (v "b") (v "x");
        Label "end"; Return (Some (v "x")) ]
  in
  assert_equal ~msg:"diamond idom" [| 0; 0; 0; 0 |] diamond.idom;
  assert_equal ~msg:"diamond back edges" [] diamond.back_edges;
  assert_equal ~msg:"diamond loops" [||] diamond.loops;
  assert_bool "entry dominates merge" (Cfg.dominates diamond 0 3);
  assert_bool "arm does not dominate merge" (not (Cfg.dominates diamond 1 3));
  (* canonical loop with a preheader: b0 -> b1(header) <-> b2, b3 exit *)
  let loop =
    Cfg.build
      [ copy (c 0L) (v "i");
        Label "top"; cmp (v "t"); JumpIfZero (v "t", "exit");
        copy (v "i") (v "x"); Jump "top";
        Label "exit"; Return (Some (v "x")) ]
  in
  assert_equal ~msg:"loop idom" [| 0; 0; 1; 1 |] loop.idom;
  assert_equal ~msg:"loop back edges" [ (2, 1) ] loop.back_edges;
  assert_equal ~msg:"loop depth" [| 0; 1; 1; 0 |] loop.depth;
  assert_equal ~msg:"loop count" 1 (Array.length loop.loops);
  let l = loop.loops.(0) in
  assert_equal ~msg:"loop header" 1 l.header;
  assert_equal ~msg:"loop body" [ 1; 2 ] l.blocks;
  assert_equal ~msg:"loop parent" None l.parent;
  assert_equal ~msg:"loop preheader" (Some 0) l.preheader;
  assert_equal ~msg:"label lookup" (Some 1) (Cfg.block_of_label loop "top");
  (* nested loops: inner depth 2, parent/children, both preheaders *)
  let nested =
    Cfg.build
      [ copy (c 0L) (v "i");
        Label "outer"; cmp (v "t1"); JumpIfZero (v "t1", "exit");
        copy (c 0L) (v "j");
        Label "inner";
        Binary { op = LessThan; src1 = v "j"; src2 = v "m"; dst = v "t2" };
        JumpIfZero (v "t2", "inner_end");
        copy (v "j") (v "x"); Jump "inner";
        Label "inner_end"; copy (v "i") (v "y"); Jump "outer";
        Label "exit"; Return (Some (v "x")) ]
  in
  assert_equal ~msg:"nested idom" [| 0; 0; 1; 2; 3; 3; 1 |] nested.idom;
  assert_equal ~msg:"nested back edges" [ (4, 3); (5, 1) ] nested.back_edges;
  assert_equal ~msg:"nested depth" [| 0; 1; 1; 2; 2; 1; 0 |] nested.depth;
  assert_equal ~msg:"nested loop count" 2 (Array.length nested.loops);
  let outer = nested.loops.(0) and inner = nested.loops.(1) in
  assert_equal ~msg:"outer header" 1 outer.header;
  assert_equal ~msg:"outer body" [ 1; 2; 3; 4; 5 ] outer.blocks;
  assert_equal ~msg:"outer children" [ 1 ] outer.children;
  assert_equal ~msg:"outer preheader" (Some 0) outer.preheader;
  assert_equal ~msg:"inner header" 3 inner.header;
  assert_equal ~msg:"inner body" [ 3; 4 ] inner.blocks;
  assert_equal ~msg:"inner parent" (Some 0) inner.parent;
  assert_equal ~msg:"inner preheader" (Some 2) inner.preheader;
  assert_bool "outer header dominates inner body" (Cfg.dominates nested 1 4);
  (* continue: two back edges to one header merge into a single loop *)
  let cont =
    Cfg.build
      [ Label "top"; JumpIfZero (v "c", "exit");
        JumpIfZero (v "d", "L2");
        Jump "top";
        Label "L2"; Jump "top";
        Label "exit"; Return (Some (c 0L)) ]
  in
  assert_equal ~msg:"continue back edges" [ (2, 0); (3, 0) ] cont.back_edges;
  assert_equal ~msg:"continue loop count" 1 (Array.length cont.loops);
  assert_equal ~msg:"continue body" [ 0; 1; 2; 3 ] cont.loops.(0).blocks;
  assert_equal ~msg:"continue merged edges"
    [ (2, 0); (3, 0) ] cont.loops.(0).back_edges;
  (* unreachable block has no dominator and joins no loop *)
  let unreach =
    Cfg.build
      [ Jump "L"; copy (c 2L) (v "dead"); Label "L"; Return (Some (c 0L)) ]
  in
  assert_equal ~msg:"unreachable idom" [| 0; -1; 0 |] unreach.idom;
  assert_equal ~msg:"unreachable back edges" [] unreach.back_edges;
  assert_bool "entry does not dominate unreachable"
    (not (Cfg.dominates unreach 0 1));
  (* self loop *)
  let self = Cfg.build [ Label "L"; Jump "L" ] in
  assert_equal ~msg:"self back edge" [ (0, 0) ] self.back_edges;
  assert_equal ~msg:"self body" [ 0 ] self.loops.(0).blocks;
  assert_equal ~msg:"self depth" [| 1 |] self.depth;
  (* empty body *)
  let empty = Cfg.build [] in
  assert_equal ~msg:"empty blocks" 0 (Array.length empty.blocks);
  assert_equal ~msg:"empty loops" [||] empty.loops

(* ---------- LICM: loop-invariant code motion ---------- *)

let test_licm _ =
  let open Tacky in
  let ctx : Context.t = Context.create () in
  List.iter
    (fun n -> Symbols.add_automatic_var ctx.symbols n ~t:Types.Int)
    [ "i"; "n"; "m"; "t"; "c"; "j"; "x" ];
  let v s = Var s in
  let k i = Constant (i, Types.Int) in
  let hoist = Tacky_opt.hoist_loop_invariants ctx in
  (* invariant product in the loop guard moves to the existing preheader *)
  let body =
    [ Copy { src = k 0L; dst = v "i" };
      Label "top";
      Binary { op = Multiply; src1 = v "n"; src2 = v "m"; dst = v "t" };
      Binary { op = LessThan; src1 = v "i"; src2 = v "t"; dst = v "c" };
      JumpIfZero (v "c", "exit");
      Binary { op = Add; src1 = v "i"; src2 = k 1L; dst = v "i" };
      Jump "top";
      Label "exit";
      Return (Some (v "i")) ]
  in
  assert_equal ~msg:"hoist invariant product"
    [ Copy { src = k 0L; dst = v "i" };
      Binary { op = Multiply; src1 = v "n"; src2 = v "m"; dst = v "t" };
      Label "top";
      Binary { op = LessThan; src1 = v "i"; src2 = v "t"; dst = v "c" };
      JumpIfZero (v "c", "exit");
      Binary { op = Add; src1 = v "i"; src2 = k 1L; dst = v "i" };
      Jump "top";
      Label "exit";
      Return (Some (v "i")) ]
    (hoist body);
  (* a result read after the loop is not hoisted (zero-iteration safety) *)
  let liveout =
    [ Copy { src = k 7L; dst = v "x" };
      Label "top";
      JumpIfZero (v "c", "exit");
      Copy { src = k 99L; dst = v "x" };
      Jump "top";
      Label "exit";
      Return (Some (v "x")) ]
  in
  assert_equal ~msg:"live-out result stays" liveout (hoist liveout);
  (* a variable with a second, variant definition (induction reset) is not
     hoisted out of the loop *)
  let reset =
    [ Label "top";
      JumpIfZero (v "c", "exit");
      Copy { src = k 0L; dst = v "j" };
      Binary { op = Add; src1 = v "j"; src2 = k 1L; dst = v "j" };
      Jump "top";
      Label "exit";
      Return (Some (v "j")) ]
  in
  assert_equal ~msg:"multi-def reset stays" reset (hoist reset);
  (* an entry-header loop gets a fresh preheader when something hoists *)
  let entry =
    [ Label "top";
      Binary { op = Multiply; src1 = v "n"; src2 = v "m"; dst = v "t" };
      Binary { op = LessThan; src1 = v "i"; src2 = v "t"; dst = v "c" };
      JumpIfZero (v "c", "exit");
      Binary { op = Add; src1 = v "i"; src2 = k 1L; dst = v "i" };
      Jump "top";
      Label "exit";
      Return (Some (v "i")) ]
  in
  assert_equal ~msg:"entry preheader created"
    [ Label "licm_pre.0";
      Binary { op = Multiply; src1 = v "n"; src2 = v "m"; dst = v "t" };
      Jump "top";
      Label "top";
      Binary { op = LessThan; src1 = v "i"; src2 = v "t"; dst = v "c" };
      JumpIfZero (v "c", "exit");
      Binary { op = Add; src1 = v "i"; src2 = k 1L; dst = v "i" };
      Jump "top";
      Label "exit";
      Return (Some (v "i")) ]
    (hoist entry)

(* ---------- IV: induction-variable strength reduction ---------- *)

let test_iv _ =
  let open Tacky in
  let ctx : Context.t = Context.create () in
  Symbols.add_automatic_var ctx.symbols "i" ~t:Types.Int;
  Symbols.add_automatic_var ctx.symbols "b" ~t:(Types.Pointer Types.Int);
  Symbols.add_automatic_var ctx.symbols "addr" ~t:(Types.Pointer Types.Int);
  Symbols.add_automatic_var ctx.symbols "v" ~t:Types.Int;
  let v s = Var s in
  let k i = Constant (i, Types.Int) in
  let reduce = Tacky_opt.reduce_induction_variables ctx in
  (* a[i] with invariant pointer base b and basic IV i: the AddPtr becomes a
     copy of a derived pointer that advances by scale*step in the latch *)
  let body =
    [ Copy { src = k 0L; dst = v "i" };
      Label "top";
      AddPtr { ptr = v "b"; index = v "i"; scale = 4; dst = v "addr" };
      Load { src = v "addr"; dst = v "v" };
      Binary { op = Add; src1 = v "i"; src2 = k 1L; dst = v "i" };
      Jump "top";
      Label "exit";
      Return (Some (v "i")) ]
  in
  let p = Var "tmp.0" in
  assert_equal ~msg:"iv strength reduction"
    [ Copy { src = k 0L; dst = v "i" };
      AddPtr { ptr = v "b"; index = v "i"; scale = 4; dst = p };
      Label "top";
      Copy { src = p; dst = v "addr" };
      Load { src = v "addr"; dst = v "v" };
      Binary { op = Add; src1 = v "i"; src2 = k 1L; dst = v "i" };
      Binary { op = Add; src1 = p; src2 = Constant (4L, Types.Pointer Types.Int); dst = p };
      Jump "top";
      Label "exit";
      Return (Some (v "i")) ]
    (reduce body);
  (* a base defined in the loop by a non-AddrOf is not invariant: no change *)
  let variant_base =
    [ Copy { src = k 0L; dst = v "i" };
      Label "top";
      Binary { op = Add; src1 = v "i"; src2 = k 0L; dst = v "b" };
      AddPtr { ptr = v "b"; index = v "i"; scale = 4; dst = v "addr" };
      Load { src = v "addr"; dst = v "v" };
      Binary { op = Add; src1 = v "i"; src2 = k 1L; dst = v "i" };
      Jump "top";
      Label "exit";
      Return (Some (v "i")) ]
  in
  assert_equal ~msg:"variant base unchanged" variant_base (reduce variant_base);
  (* two in-loop definitions of i: not a basic IV, no change *)
  let multidef =
    [ Copy { src = k 0L; dst = v "i" };
      Label "top";
      AddPtr { ptr = v "b"; index = v "i"; scale = 4; dst = v "addr" };
      Load { src = v "addr"; dst = v "v" };
      Binary { op = Add; src1 = v "i"; src2 = k 1L; dst = v "i" };
      Binary { op = Add; src1 = v "i"; src2 = k 1L; dst = v "i" };
      Jump "top";
      Label "exit";
      Return (Some (v "i")) ]
  in
  assert_equal ~msg:"multi-def IV unchanged" multidef (reduce multidef)

(* ---------- SSA: dominance frontiers, construction, round-trip ---------- *)

let test_df _ =
  let open Tacky in
  let v s = Var s in
  let body =
    [ JumpIfZero (v "c", "else");
      Copy { src = v "a"; dst = v "x" }; Jump "end";
      Label "else"; Copy { src = v "b"; dst = v "x" };
      Label "end"; Return (Some (v "x")) ]
  in
  let cfg = Cfg.build body in
  assert_equal ~msg:"diamond dominance frontiers"
    [| []; [ 3 ]; [ 3 ]; [] |]
    (Cfg.dominance_frontiers cfg)

let test_ssa _ =
  let open Tacky in
  let ctx : Context.t = Context.create () in
  List.iter
    (fun n -> Symbols.add_automatic_var ctx.symbols n ~t:Types.Int)
    [ "a"; "b"; "c"; "x" ];
  let v s = Var s in
  let body =
    [ JumpIfZero (v "c", "else");
      Copy { src = v "a"; dst = v "x" }; Jump "end";
      Label "else"; Copy { src = v "b"; dst = v "x" };
      Label "end"; Return (Some (v "x")) ]
  in
  let ssa = Ssa.construct ctx [] body in
  (* a two-source phi for x is placed at the merge block *)
  assert_bool "phi placed at merge"
    (List.exists
       (function Phi { sources; _ } -> List.length sources = 2 | _ -> false)
       ssa);
  (* every variable version is assigned exactly once *)
  let defs = Hashtbl.create 16 in
  List.iter
    (fun ins ->
      let dst =
        match ins with
        | Phi { dst = Var d; _ } | Copy { dst = Var d; _ }
        | Unary { dst = Var d; _ } | Binary { dst = Var d; _ }
        | SignExtend { dst = Var d; _ } | ZeroExtend { dst = Var d; _ }
        | Truncate { dst = Var d; _ } | AddrOf { dst = Var d; _ }
        | Load { dst = Var d; _ } | AddPtr { dst = Var d; _ }
        | FunCall { dst = Var d; _ } ->
            Some d
        | _ -> None
      in
      match dst with
      | Some d ->
          Hashtbl.replace defs d
            (1 + try Hashtbl.find defs d with Not_found -> 0)
      | None -> ())
    ssa;
  Hashtbl.iter
    (fun d c -> assert_equal ~msg:("single assignment " ^ d) 1 c)
    defs;
  (* destruction removes all phis *)
  let back = Ssa.destroy ctx ssa in
  assert_bool "no phi after destroy"
    (not (List.exists (function Phi _ -> true | _ -> false) back))

let test_ssa_lower_edges _ =
  let open Tacky in
  let ctx = Context.create () in
  let cond = Var "cond" and i = Var "i" and next = Var "next" in
  let initial = Constant (1L, Types.Int) in
  List.iter
    (fun n -> Symbols.add_automatic_var ctx.symbols n ~t:Types.Int)
    [ "cond"; "i"; "next" ];
  let body =
    [ Label "entry"; JumpIfZero (cond, "loop");
      Label "loop";
      Phi { dst = i; sources = [ ("entry", initial); ("loop", next) ] };
      Binary { op = Add; src1 = i; src2 = initial; dst = next };
      JumpIfNotZero (cond, "loop");
      Label "exit"; Return (Some i) ]
  in
  let cfg = Cfg.build (Ssa.destroy ctx body) in
  let instructions label =
    let block = Option.get (Cfg.block_of_label cfg label) in
    Cfg.instrs_of_block cfg cfg.blocks.(block)
  in
  assert_bool "both entry branch outcomes initialize i"
    (List.mem (Copy { src = initial; dst = i }) (instructions "entry"));
  match List.rev (instructions "loop") with
  | JumpIfNotZero (_, taken) :: rest ->
      let advance = Copy { src = next; dst = i } in
      assert_bool "exiting the loop keeps i" (not (List.mem advance rest));
      assert_equal ~msg:"only the taken back-edge updates i"
        [ Label taken; advance; Jump "loop" ] (instructions taken)
  | _ -> assert_failure "expected a conditional back-edge"

let test_sccp _ =
  let open Tacky in
  let ctx : Context.t = Context.create () in
  List.iter
    (fun n -> Symbols.add_automatic_var ctx.symbols n ~t:Types.Int)
    [ "x"; "y" ];
  let v s = Var s in
  let c n = Constant (Int64.of_int n, Types.Int) in
  (* Both entry-to-check and the live arm-to-merge edges are implicit. The
     dead arm's different constant must not prevent folding the phi. *)
  let body =
    [ Copy { src = c 1; dst = v "x" }; Label "check";
      JumpIfZero (v "x", "else");
      Copy { src = c 7; dst = v "y" };
      Label "end"; Return (Some (v "y"));
      Label "else"; Copy { src = c 99; dst = v "y" }; Jump "end" ]
  in
  let opt = Sccp.optimize ctx (Ssa.construct ctx [] body) in
  let ret_var =
    match List.find (function Return _ -> true | _ -> false) opt with
    | Return (Some (Var s)) -> s
    | _ -> assert false
  in
  assert_bool "merge phi folded to the reachable arm's constant"
    (List.exists
       (function
         | Copy { src = Constant (7L, _); dst = Var d } -> d = ret_var
         | _ -> false)
       opt)

let test_ssa_cleanup _ =
  let open Tacky in
  let ctx = Context.create () in
  List.iter (fun name -> Symbols.add_automatic_var ctx.symbols name ~t:Types.Int)
    [ "input"; "computed"; "selected"; "unused"; "cond"; "invariant"; "dead"; "next" ];
  Symbols.add_static_var ctx.symbols "published" ~t:Types.Int
    ~init:Symbols.Tentative ~global:true;
  let v name = Var name in
  let zero = Constant (0L, Types.Int) and one = Constant (1L, Types.Int) in
  let calc = Binary { op = Add; src1 = v "input"; src2 = one; dst = v "computed" } in
  let body =
    [ Label "entry"; JumpIfZero (one, "join");
      Label "live"; calc; Jump "join";
      Label "unreachable"; Copy { src = zero; dst = v "published" }; Jump "join";
      Label "join";
      Phi { dst = v "selected";
        sources = [ ("entry", v "input"); ("live", v "computed"); ("unreachable", zero) ] };
      Binary { op = Multiply; src1 = v "selected"; src2 = v "input"; dst = v "unused" };
      Copy { src = v "selected"; dst = v "published" }; Return (Some (v "selected")) ]
  in
  let printer instructions = String.concat "\n" (List.map show_instruction instructions) in
  assert_equal ~printer
    [ Label "entry"; Label "live"; calc; Jump "join"; Label "join";
      Copy { src = v "computed"; dst = v "published" }; Return (Some (v "computed")) ]
    (body |> Sccp.optimize ctx |> Ssa.cleanup ctx);
  let back = JumpIfNotZero (v "cond", "loop") in
  let cycle =
    [ Label "entry"; Jump "loop"; Label "loop";
      Phi { dst = v "invariant"; sources = [ ("entry", v "input"); ("loop", v "invariant") ] };
      Phi { dst = v "dead"; sources = [ ("entry", zero); ("loop", v "next") ] };
      Binary { op = Add; src1 = v "dead"; src2 = one; dst = v "next" }; back;
      Label "exit"; Return (Some (v "invariant")) ]
  in
  assert_equal ~printer
    [ Label "entry"; Jump "loop"; Label "loop"; back;
      Label "exit"; Return (Some (v "input")) ]
    (Ssa.cleanup ctx cycle)

let test_gvn _ =
  let open Tacky in
  let ctx : Context.t = Context.create () in
  List.iter
    (fun n -> Symbols.add_automatic_var ctx.symbols n ~t:Types.Int)
    [ "a"; "b"; "t1"; "t2"; "t3" ];
  let v s = Var s in
  let add x y dst = Binary { op = Add; src1 = v x; src2 = v y; dst = v dst } in
  (* a+b in the entry dominates b+a (then arm) and a+b (else arm); all three
     must value-number to the single entry computation, across blocks and
     operand order — beyond what the syntactic CSE can match. *)
  let body =
    [ add "a" "b" "t1";
      JumpIfZero (v "a", "else");
      add "b" "a" "t2"; Jump "end";
      Label "else"; add "a" "b" "t3";
      Label "end"; Return (Some (v "t1")) ]
  in
  let opt = Gvn.optimize ctx (Ssa.construct ctx [ "a"; "b" ] body) in
  let adds =
    List.filter (function Binary { op = Add; _ } -> true | _ -> false) opt
  in
  assert_equal ~msg:"redundant additions value-numbered to one" 1
    (List.length adds)

let test_value_ranges _ =
  let open Tacky in
  let ctx = Context.create () in
  List.iter (fun name -> Symbols.add_automatic_var ctx.symbols name ~t:Types.Int)
    [ "i"; "next"; "loop_test"; "index"; "arg"; "nonnegative"; "positive"; "negative" ];
  let v name = Var name in
  let c n = Constant (Int64.of_int n, Types.Int) in
  let op op a b dst = Binary { op; src1 = a; src2 = b; dst = v dst } in
  let loop =
    [ Label "entry"; Jump "head"; Label "head";
      Phi { dst = v "i"; sources = [ ("entry", c 0); ("body", v "next") ] };
      op LessThan (v "i") (c 1024) "loop_test";
      JumpIfZero (v "loop_test", "exit"); Label "body";
      op Add (v "i") (c 1) "next";
      op Mod (v "next") (c 1024) "index";
      Jump "head"; Label "exit"; Return (Some (v "i")) ]
  in
  assert_bool "counting-loop true edge proves the signed dividend nonnegative"
    (List.mem (op BitAnd (v "next") (c 1023) "index") (Value_range.optimize ctx loop));
  let branch =
    [ Label "entry"; op GreaterOrEqual (v "arg") (c 0) "nonnegative";
      JumpIfZero (v "nonnegative", "negative"); Label "positive";
      op Mod (v "arg") (c 32) "positive"; Return (Some (v "positive"));
      Label "negative"; op Mod (v "arg") (c 32) "negative"; Return (Some (v "negative")) ]
  in
  let opt = Value_range.optimize ctx branch in
  assert_bool "nonnegative branch masks the dividend"
    (List.mem (op BitAnd (v "arg") (c 31) "positive") opt);
  assert_bool "negative branch keeps signed remainder"
    (List.mem (op Mod (v "arg") (c 32) "negative") opt)

let range_wrap_case =
  ( "range_wrap",
    {|
int narrowed(int n) {
    if (n >= 0) return (signed char)n % 16;
    return n % 16;
}
long wrapped(unsigned n) {
    if (n >= 4294967280U) return ((long)(n + 8U) - 100L) % 32L;
    return -1L;
}
int main(void) {
    int sum = 0;
    for (int i = 0; i < 1024; i++) sum += (i + 1) % 1024;
    return !(sum == 523776 && narrowed(129) == -15 && narrowed(-17) == -1
             && wrapped(4294967295U) == -29L && wrapped(4294967280U) == 20L);
}
|} )

let test_scalar_iv _ =
  let open Tacky in
  let ctx = Context.create () in
  List.iter (fun name -> Symbols.add_automatic_var ctx.symbols name ~t:Types.Int)
    [ "arg"; "factor"; "i"; "next"; "cmp"; "product" ];
  Symbols.add_static_var ctx.symbols "sink" ~t:Types.Int
    ~init:Symbols.Tentative ~global:true;
  let v name = Var name in
  let c n = Constant (Int64.of_int n, Types.Int) in
  let op op a b dst = Binary { op; src1 = a; src2 = b; dst = v dst } in
  let body =
    [ Label "entry"; Copy { src = v "arg"; dst = v "factor" }; Jump "head";
      Label "head";
      Phi { dst = v "i"; sources = [ ("entry", c 7); ("latch", v "next") ] };
      op LessThan (v "i") (c 1) "cmp"; JumpIfNotZero (v "cmp", "exit");
      Label "latch"; op Multiply (v "factor") (v "i") "product";
      Copy { src = v "product"; dst = v "sink" };
      op Subtract (v "i") (c 3) "next"; Jump "head";
      Label "exit"; Return (Some (v "i")) ]
  in
  let cfg = Cfg.build (Scalar_iv.optimize ctx body) in
  let has_product ins = List.exists (function Binary { op = Multiply; _ } -> true | _ -> false) ins in
  let instructions label =
    let b = Option.get (Cfg.block_of_label cfg label) in
    Cfg.instrs_of_block cfg cfg.blocks.(b)
  in
  assert_bool "derived product is initialized before entering the loop"
    (has_product (instructions "entry"));
  assert_bool "latch reads the recurrence instead of multiplying"
    (not (has_product (instructions "latch")) &&
     List.exists (function Binary { op = Add; _ } -> true | _ -> false) (instructions "latch"))

let scalar_iv_case =
  ( "scalar_iv_steps",
    {|
int nested(int bound) {
    int sum = 0;
    for (int i = 2; i < 5; ++i)
        for (int j = 7; j >= bound; j -= 3) sum += i * j;
    return sum;
}
unsigned wrapping(unsigned factor) {
    unsigned i = 4294967294U;
    unsigned sum = 0;
    for (int round = 0; round < 3; ++round) {
        sum += i * factor;
        i += 3U;
    }
    return sum;
}
int changing_factor(void) {
    int factor = 3;
    int *p = &factor;
    int sum = 0;
    for (int i = 2; i < 8; i += 2) {
        sum += i * factor;
        ++*p;
    }
    return sum;
}
unsigned counted(unsigned n, unsigned factor, unsigned count) {
    unsigned total = 13U;
    for (unsigned i = 0U; i < count; ++i) {
        total ^= n * factor;
        n -= 7U;
    }
    return total;
}
int main(void) {
    unsigned counts[2] = {0U, 1U};
    for (int i = 0; i < 2; ++i) {
        unsigned expected = i == 0 ? 13U : 1542U;
        if (counted(91U, 17U, counts[i]) != expected) return 1;
    }
    return !(nested(1) == 108 && nested(8) == 0 && wrapping(3U) == 9U
             && changing_factor() == 52);
}
|} )

let test_load_aliases _ =
  let open Tacky in
  let ctx = Context.create () in
  let local name t = Symbols.add_automatic_var ctx.symbols name ~t in
  local "p" (Types.Pointer Types.Int);
  local "other" (Types.Pointer Types.UChar);
  List.iter (fun name -> local name Types.Int) [ "before"; "after"; "value"; "cond" ];
  let v name = Var name in
  let first = Load { src = v "p"; dst = v "before" } in
  let pattern offset =
    [ first;
      AddPtr { ptr = v "p"; index = Constant (offset, Types.Long); scale = 1; dst = v "other" };
      Store { src = Constant (7L, Types.UChar); dst = v "other" };
      Load { src = v "p"; dst = v "after" }; Return (Some (v "after")) ]
  in
  let loads after = List.filter (function Load _ -> true | _ -> false) after in
  assert_equal ~msg:"adjacent byte store preserves the four-byte load" 1
    (List.length (loads (Tacky_opt.eliminate_redundant ctx (pattern 4L))));
  assert_equal ~msg:"store to the final byte of the load forces a reload" 2
    (List.length (loads (Tacky_opt.eliminate_redundant ctx (pattern 3L))));
  let body =
    [ Label "head"; first; Store { src = v "value"; dst = v "p" };
      JumpIfNotZero (v "cond", "head"); Return (Some (v "before")) ]
  in
  assert_bool "the back-edge store cannot forward into the first iteration"
    (List.mem first (Tacky_opt.eliminate_redundant ctx body))

let alias_load_case =
  ( "alias_writes",
    {|
int global_value = 4;
int adjacent(int *p) {
    int old = *p;
    p[1] = 7;
    return old + *p;
}
int overlap(unsigned *p) {
    unsigned old = *p;
    ((unsigned char *)p)[1] = 0;
    return old == *p;
}
int changing_base(int *p, int *q, int select) {
    int old = *p;
    if (select) q = p;
    *q = 7;
    return old + *p;
}
int direct_change(void) {
    int *p = &global_value;
    int old = *p;
    global_value = 7;
    return old + *p;
}
int main(void) {
    int a[2] = {3, 9};
    int b = 5;
    unsigned u = 256U;
    int first = adjacent(a);
    int separate = changing_base(a, &b, 0);
    int same = changing_base(a, &b, 1);
    return !(first == 6 && a[1] == 7 && separate == 6 && b == 7 && same == 10
             && overlap(&u) == 0 && u == 0U && direct_change() == 11);
}
|} )

let test_pre _ =
  let open Tacky in
  let ctx = Context.create () in
  List.iter (fun name -> Symbols.add_automatic_var ctx.symbols name ~t:Types.Int)
    [ "a"; "b"; "factor"; "cond"; "prior"; "picked"; "carried"; "product"; "result";
      "i"; "next"; "next_product" ];
  let v name = Var name in
  let c n = Constant (Int64.of_int n, Types.Int) in
  let binary op a b dst = Binary { op; src1 = a; src2 = b; dst = v dst } in
  let phi name sources = Phi { dst = v name; sources } in
  let sources name ins =
    List.find_map (function Phi { dst; sources } when dst = v name -> Some sources | _ -> None) ins
    |> Option.get
  in
  let diamond op falls_through =
    let arm = [ Label "arm"; binary op (v "b") (v "factor") "prior"; Jump "join" ] in
    let join =
      [ Label "join";
        phi "picked" [ ("entry", v "a"); ("arm", v "b") ];
        phi "carried" [ ("entry", c 1); ("arm", v "prior") ];
        binary op (v "factor") (v "picked") "product";
        binary Add (v "product") (v "carried") "result"; Return (Some (v "result")) ]
    in
    if falls_through then
      [ Label "entry"; JumpIfZero (v "cond", "arm") ] @ join @ arm
    else [ Label "entry"; JumpIfZero (v "cond", "join") ] @ arm @ join
  in
  List.iter (fun falls_through ->
    let opt = Pre.optimize ctx (diamond Multiply falls_through) in
    let incoming = sources "product" opt in
    assert_equal (v "prior") (List.assoc "arm" incoming);
    let edge, inserted = List.find (fun (label, _) -> label <> "arm") incoming in
    assert_bool "insertion runs on the critical edge" (edge <> "entry");
    assert_equal (c 1) (List.assoc edge (sources "carried" opt));
    let cfg = Cfg.build opt in
    let block = Option.get (Cfg.block_of_label cfg edge) in
    let edge_body = Cfg.instrs_of_block cfg cfg.blocks.(block) in
    assert_bool "edge product uses the matching phi input"
      (List.exists (function
        | Binary { op = Multiply; src1; src2; dst } ->
            dst = inserted && List.sort compare [ src1; src2 ] = [ v "a"; v "factor" ]
        | _ -> false) edge_body)) [ false; true ];
  let divide = binary Divide (v "factor") (v "picked") "product" in
  assert_bool "PRE keeps a potentially trapping division at the join"
    (List.mem divide (Pre.optimize ctx (diamond Divide false)));
  let loop use_next =
    [ Label "entry"; Jump "head"; Label "head";
      phi "i" [ ("entry", v "a"); ("latch", v "next") ];
      binary Multiply (v "i") (v "factor") "product";
      JumpIfZero (v "cond", "exit"); Label "latch";
      binary Add (v "i") (c 1) "next";
      binary Multiply (v (if use_next then "next" else "i")) (v "factor") "next_product";
      Jump "head"; Label "exit"; Return (Some (v "product")) ]
  in
  assert_equal (v "next_product")
    (List.assoc "latch" (sources "product" (Pre.optimize ctx (loop true))));
  assert_bool "the product of the previous induction value is unavailable on the back edge"
    (List.mem (binary Multiply (v "i") (v "factor") "product") (Pre.optimize ctx (loop false)))

let pre_case =
  ( "pre_paths",
    {|
int product(int a, int b, int factor, int select) {
    int value = a;
    int extra = 1;
    if (select) {
        value = b;
        extra = b * factor;
    }
    return factor * value + extra;
}
int main(void) {
    return !(product(3, 5, 7, 0) == 22 && product(3, 5, 7, 1) == 70
             && product(-3, -5, 7, 0) == -20 && product(-3, -5, 7, 1) == -70);
}
|} )

let ssa_regressions =
  [ ( "fallthrough_phi",
      {|
int choose(int cond) {
    int result = 7;
    if (cond) result = 12;
    return result;
}
int main(void) { return 10 * choose(0) + choose(1); }
|} );
    ( "static_condition",
      {|
int enabled = 1;
int choose(int cond) {
    int result = 7;
    if (cond) {
        if (enabled) result = 12;
        else enabled = 1;
    }
    return result;
}
int main(void) { return 10 * choose(0) + choose(1); }
|} );
    ( "loop_at_entry",
      {|
int count_down(int n, int *remaining) {
    while (*remaining > 0) {
        --*remaining;
        n -= 2;
    }
    return n;
}
int main(void) {
    int remaining = 2;
    int first = count_down(11, &remaining);
    return 10 * first + count_down(6, &remaining);
}
|} );
    ( "gvn_aliasing",
      {|
int update(int *p) { *p = 6; return 0; }
int compute(int offset) {
    int x = 4, y = 4;
    int *px = &x, *py = &y;
    int before = x + offset;
    update(px);
    *py = 9;
    int after = x + offset;
    return 10 * before + after + *py;
}
int main(void) { return compute(3); }
|} );
    ( "gvn_conversion_width",
      {|
int convert(int x) {
    unsigned char byte = (unsigned char)x;
    unsigned short halfword = (unsigned short)x;
    return (halfword >> 8) + byte;
}
int main(void) { return convert(4660); }
|} );
    ( "gvn_signedness",
      {|
int compare(int x, int y) {
    int signed_lt = x < y;
    int unsigned_lt = (unsigned int)x < (unsigned int)y;
    return 2 * signed_lt + unsigned_lt;
}
int main(void) { return compare(-7, 2); }
|} ) ]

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
           "algebra" >:: test_algebra;
           "propagation" >:: test_propagation;
           "thread_jumps" >:: test_thread_jumps;
           "dead_stores" >:: test_dead_stores;
           "conversion_fold" >:: test_conversion_fold;
           "switch_norm" >:: test_switch_norm;
           "semantic_errors" >:: test_semantic_errors;
           "lexer_types" >:: test_lexer_types;
           "type_errors" >:: test_type_errors;
           "driver" >:: test_driver;
           "context" >:: test_context;
           "cfg" >:: test_cfg;
           "licm" >:: test_licm;
           "iv" >:: test_iv;
           "df" >:: test_df;
           "ssa" >:: test_ssa;
           "ssa_lower_edges" >:: test_ssa_lower_edges;
           "ssa_cleanup" >:: test_ssa_cleanup;
           "sccp" >:: test_sccp;
           "gvn" >:: test_gvn;
           "ssa_value_ranges" >::: [ "ir" >:: test_value_ranges; ssa_test range_wrap_case ];
           "ssa_scalar_iv" >::: [ "ir" >:: test_scalar_iv; ssa_test scalar_iv_case ];
           "load_aliases" >::: [ "ir" >:: test_load_aliases; differential_test alias_load_case;
                                ssa_test ("alias_writes_ssa", snd alias_load_case) ];
           "ssa_pre" >::: [ "ir" >:: test_pre; ssa_test pre_case ];
           "ssa_roundtrip" >::: List.map ssa_test programs;
           "ssa_regressions" >::: List.map ssa_test ssa_regressions;
         ])