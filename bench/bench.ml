(* Performance benchmark for occc. Compiles a handful of representative kernels
   in several modes (O0, O1, O1+SSA, and gcc -O2 as a reference ceiling), checks
   every mode against gcc for correctness, then reports two metrics:

   - static instruction count of the emitted assembly (deterministic), and
   - best-of-N wall-clock runtime (the headline speedup signal).

   Run with: dune exec bench/bench.exe -- [trials]
   Kernels are prelude-free and return a checksum byte, so the assembly contains
   only the code under test and the exit status doubles as a correctness check. *)

open Occc

(* ---------- subprocess helpers ---------- *)

let run_capture cmd args =
  let argv = Array.of_list (cmd :: args) in
  let ic, oc, ec = Unix.open_process_args_full cmd argv (Unix.environment ()) in
  let out = In_channel.input_all ic in
  let err = In_channel.input_all ec in
  let status = Unix.close_process_full (ic, oc, ec) in
  let code =
    match status with
    | Unix.WEXITED n -> n
    | Unix.WSIGNALED n -> 128 + n
    | Unix.WSTOPPED n -> 128 + n
  in
  (out, err, code)

let with_temp_dir f =
  let dir = Filename.temp_file "occc_bench" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  Fun.protect
    ~finally:(fun () ->
      Array.iter
        (fun name -> try Sys.remove (Filename.concat dir name) with _ -> ())
        (Sys.readdir dir);
      try Unix.rmdir dir with _ -> ())
    (fun () -> f dir)

(* ---------- kernels (supported C subset, no prelude) ---------- *)

let kernels =
  [
    ( "loop_sum",
      {|
int main(void) {
    long acc = 0;
    long k = 7;
    for (long i = 0; i < 10000000L; i++) {
        acc += i * 3 + k;
        acc += (i % 5);
    }
    return (int)(acc % 251);
}
|} );
    ( "fib",
      {|
int fib(int n) { if (n < 2) return n; return fib(n - 1) + fib(n - 2); }
int main(void) { return fib(30) % 251; }
|} );
    ( "collatz",
      {|
int main(void) {
    long acc = 0;
    for (long i = 1; i < 100000L; i++) {
        long x = i;
        while (x != 1) {
            if (x % 2 == 0) x = x / 2; else x = 3 * x + 1;
            acc += x;
        }
    }
    return (int)(acc % 251);
}
|} );
    ( "array",
      {|
int main(void) {
    long a[1024];
    for (int i = 0; i < 1024; i++) a[i] = (long)i * i;
    long acc = 0;
    for (int r = 0; r < 10000; r++)
        for (int i = 0; i < 1024; i++) acc += a[i] + a[(i + 1) % 1024];
    return (int)(acc % 251);
}
|} );
    ( "nested",
      {|
int main(void) {
    long acc = 0;
    for (long i = 0; i < 3000; i++)
        for (long j = 0; j < 3000; j++) acc += (i * j) % 97;
    return (int)(acc % 251);
}
|} );
    (* SCCP proves that the mode-1 path is the only executable one. *)
    ( "sccp_loop_flag",
      {|
int main(void) {
    unsigned long acc = 7UL;
    int mode = 1;
    for (unsigned long i = 0UL; i < 10000000UL; i++) {
        if (mode) {
            acc += i & 7UL;
            mode = 1;
        } else {
            acc ^= i;
            mode = 0;
        }
    }
    return (int)(acc % 251UL);
}
|} );
    (* The loop starts at a fixed point of the divisor update. *)
    ( "sccp_fixed_divisor",
      {|
int main(void) {
    unsigned long acc = 0UL;
    unsigned long divisor = 97UL;
    for (unsigned long i = 0UL; i < 10000000UL; i++) {
        acc += (i ^ acc) % divisor;
        divisor = (divisor + 97UL) / 2UL;
    }
    return (int)(acc % 251UL);
}
|} );
    (* The dominating quotient and both arms compute the same division.
       Numbering the commuted XOR operands lets GVN reuse the quotient. *)
    ( "gvn_commuted_division",
      {|
int main(void) {
    unsigned long state = 123456789UL;
    unsigned long total = 0UL;
    for (unsigned long i = 0UL; i < 8000000UL; i++) {
        unsigned long divisor = (i & 31UL) + 17UL;
        unsigned long quotient = (state ^ i) / divisor;
        total += quotient;
        if (i & 1UL)
            state += (i ^ state) / divisor;
        else
            state ^= (i ^ state) / divisor;
    }
    return (int)((total ^ state) % 251UL);
}
|} );
  ]

(* ---------- modes ---------- *)

let occc_modes =
  [
    ("O0/regs", { Settings.platform = Settings.Linux; debug = false; opt_level = 0; regalloc = true; ssa = false });
    ("O1/regs", { Settings.platform = Settings.Linux; debug = false; opt_level = 1; regalloc = true; ssa = false });
    ("O1/ssa", { Settings.platform = Settings.Linux; debug = false; opt_level = 1; regalloc = true; ssa = true });
  ]

let gcc_build dir source =
  let src = Filename.concat dir "ref.c" in
  Out_channel.with_open_text src (fun oc -> output_string oc source);
  let exe = Filename.chop_extension src ^ ".exe" in
  let _, err, code = run_capture "gcc" [ "-O2"; "-w"; src; "-o"; exe ] in
  if code <> 0 then failwith ("gcc reference failed: " ^ err);
  exe

(* ---------- metrics ---------- *)

(* Count instruction lines in AT&T assembly: skip blanks, directives (.foo) and
   labels (name:); a "label: instr" line counts its instruction part. *)
let count_instrs path =
  In_channel.with_open_text path (fun ic ->
      let n = ref 0 in
      (try
         while true do
           let s = String.trim (input_line ic) in
           if s <> "" && s.[0] <> '.' then
             let body =
               match String.index_opt s ':' with
               | Some i -> String.trim (String.sub s (i + 1) (String.length s - i - 1))
               | None -> s
             in
             if body <> "" && body.[0] <> '.' then incr n
         done
       with End_of_file -> ());
      !n)

(* Best-of-[trials] wall-clock seconds; also returns the exit status. *)
let time_exe exe trials =
  let best = ref infinity in
  let code = ref 0 in
  for _ = 1 to trials do
    let t0 = Unix.gettimeofday () in
    let _, _, c = run_capture exe [] in
    let dt = Unix.gettimeofday () -. t0 in
    code := c;
    if dt < !best then best := dt
  done;
  (!best, !code)

(* ---------- driver ---------- *)

let () =
  let trials =
    if Array.length Sys.argv > 1 then int_of_string Sys.argv.(1) else 5
  in
  Printf.printf "occc benchmark (best of %d trials)\n%!" trials;
  List.iter
    (fun (name, source) ->
      with_temp_dir (fun dir ->
          let ref_exe = gcc_build dir source in
          let _, expected = time_exe ref_exe 1 in
          Printf.printf "\n%s (checksum %d)\n" name expected;
          Printf.printf "  %-10s %10s %10s %9s\n" "mode" "asm-insns" "best-ms" "speedup";
          let base = ref None in
          let report mode asm exe =
            let insns = count_instrs asm in
            let secs, code = time_exe exe trials in
            if code <> expected then
              failwith (Printf.sprintf "%s [%s]: exit %d <> gcc %d" name mode code expected);
            (match !base with None -> base := Some secs | Some _ -> ());
            let speedup = match !base with Some b -> b /. secs | None -> 1.0 in
            Printf.printf "  %-10s %10d %10.2f %8.2fx\n" mode insns (secs *. 1000.0) speedup
          in
          List.iter
            (fun (mode, settings) ->
              let src = Filename.concat dir "k.c" in
              Out_channel.with_open_text src (fun oc -> output_string oc source);
              Compile.compile ~settings Settings.Executable src;
              let asm = Filename.chop_extension src ^ ".s" in
              let exe =
                Filename.concat dir
                  (String.map (fun c -> if c = '/' then '_' else c) mode ^ ".exe")
              in
              let _, err, code = run_capture "gcc" [ asm; "-o"; exe ] in
              if code <> 0 then
                failwith (Printf.sprintf "gcc assemble failed (%s):\n%s" asm err);
              report mode asm exe)
            occc_modes;
          let ref_secs, _ = time_exe ref_exe trials in
          let speedup = match !base with Some b -> b /. ref_secs | None -> 1.0 in
          Printf.printf "  %-10s %10s %10.2f %8.2fx\n" "gcc -O2" "-" (ref_secs *. 1000.0) speedup))
    kernels
