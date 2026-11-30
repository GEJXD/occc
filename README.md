# occc

`occc` is a simple C-subset compiler based on the C17 standard, implemented in OCaml. It is based on Nora Sandler's book *Write a C Compiler*.

This project is for learning compiler, it is not intended for compiling real C projects.

## supported features

### Type system

The integer family: `char`, `signed char`, `unsigned char`, `short`,
`unsigned short`, `int`, `unsigned int`, `long`, `unsigned long`, plus the
`signed`/`unsigned`/`long`/`short` specifier combinations (`signed int`,
`long int`, `unsigned short int`, ...). Plain `char` is signed on this
target. Function parameters can also be `void`.

The fixed-width names `int8_t`, `uint8_t`, `int16_t`, `uint16_t`, `int32_t`,
`uint32_t`, `int64_t`, `uint64_t` are built-in type specifiers (aliases for
the corresponding types above) and need no `#include`; they must be used on
their own (`unsigned int32_t` is invalid). Including `<stdint.h>` is not
supported; the built-in names above replace it.

Integer promotions (`char`- and `short`-sized operands become `int`) and the
usual arithmetic conversions are applied to operators; assignments, returns,
arguments and conditional branches convert implicitly, and explicit casts
`(unsigned long)x` are supported. `long long` is not supported.

Pointers: any object type can be pointed at (`int *`, `char **`, `void *`,
...), with address-of `&`, dereference `*`, null pointer constant `0`,
pointer arithmetic (`p + n`, `p - n`, `p - q`, scaled by the pointee size),
pointer comparisons and casts. `void` is supported as a function return
type (with `return;`); `void` variables and parameters are rejected.

Arrays: fixed-size (`int a[10]`, `int m[2][3]`) with brace initializers
(`{1,2,3}`, nested `{{1,2},{3,4}}`, or flat brace elision), size inference
(`int a[] = {...}`), subscripting `a[i]`, `sizeof`, and array-to-pointer
decay (passing `a` where `int *` is expected; `a[i]` lowers to `*(a+i)`).
Array parameters decay to pointers. Pointers to arrays (`int (*p)[3]`) are
supported. Variable-length arrays are not supported.

Strings: string literals `"hello"` (with escapes and adjacent-literal
concatenation) are static `char` arrays; they decay to `char *` and can
initialize a char array (`char s[] = "hi";`).

Structs: `struct S { ... };` definitions with member access `s.x` and
`p->x`, `sizeof`, assignment (by-value copy), brace initializers, nested
structs, arrays of structs, and array members. Structs are passed and
returned by value following the System V AMD64 ABI (registers for <= 16
bytes, stack / hidden sret pointer otherwise). `union`, flexible array
members, and anonymous structs are not supported.

Typedefs: `typedef int myint;`, `typedef int (*unary)(int);`, and
`typedef struct S { ... } S;` create type aliases usable anywhere a type
specifier is allowed. Typedef names obey block scope and may be shadowed by
ordinary identifiers in inner scopes; redefining a typedef to the same type in
the same scope is allowed.

Enums: `enum Color { RED, GREEN = 5, BLUE };` and anonymous `enum { ... };`.
Enumeration constants are `int` values (auto-incrementing unless given an
explicit integer constant expression) usable in constant expressions such as
array sizes and `case` labels. Each enum type is compatible with `int`.

Function pointers: `int (*fp)(int) = &f;` (or `= f;`, since a function
designator decays to a pointer), indirect calls `fp(x)` and `(*fp)(x)`,
typedefs of function-pointer type, arrays of function pointers, and function
pointers as parameters, struct members, and return types. Function pointers
support assignment, comparison, null-pointer constants, and casts, but not
arithmetic. Calls through function pointers follow the same System V ABI as
direct calls (including stack arguments and large-struct sret returns).

### Storage class

support `extern` and `static` keywords. 

support file scope declarations and multi-file compilation.

### Expressions

- Unary Operators: `-`, `+`, `~`, `!`, `++`, `--`, `&` (address-of), `*` (dereference), `sizeof`
- Binary Operators: `+`, `-`, `*`, `/`, `%`, `&`, `|`, `^`, `<<`, `>>`, `&&`, `||`, `==`, `!=`, `<`, `<=`, `>`, `>=`
- Compound Operators: `+=`, `-=`, `*=`, `/=`, `%=`, `&=`, `|=`, `^=`, `<<=`, `>>=`
- Assignment: `=`
- Conditional Operator: `cond ? then_exp : else_exp`
- Function Call, including indirect calls through function pointers.
- Postfix: array subscript `a[i]`, struct member `s.x`, pointer member `p->x`

### Statements

- Sequence statements, null statement (single `;`)
- Branch Statements: `if (cond) stmts`, `if (cond) stmts else stmts`
- Loops: `while (cond) stmts`, `do stmts while (cond)`, `for (init; cond; post) stmts`
- Loop Control: `break`, `continue`
- Jump Statements: `goto label`, labeled statements `label: stmt`
- Switch Statements: `switch (cond) stmt`, `case <const-exp>: stmt`, `default: stmt` (with fallthrough)
- Return: `return exp;`, `return;` (in void functions)

### Declaractions
- top-level declaractions / definitions: include variables and functions
- block: { ... }
- `typedef` type aliases and `enum` definitions (file or block scope)

### unsupported features

Floating-Points, Dynamic Memory Allocation, comma-separated declarators (`int a, b;`), the comma operator, `long long`, `union`, variable-length arrays, anonymous structs/unions, flexible array members, etc.

### Literals

Integer literals in decimal (`42`), hexadecimal (`0xFF`), and octal (`010`)
form, with optional `u`/`U` and `l`/`L` suffixes in either order (`10UL`,
`0xFFu`). The type is the first candidate that fits the value, following C17
rules (decimal literals without a `u` suffix are never unsigned). Values wrap
to their type's width.

Character constants (`'a'`, `'\n'`, `'\x41'`, `'\101'`) have type `int`.

String literals (`"hello"`, `"a\nb"`, `"ab" "cd"`) support the same escape
sequences as character constants and adjacent-literal concatenation. Each is
a static, NUL-terminated `char` array that decays to `char *`.

### Optimizations

With `-O1`, a TACKY-level optimization pipeline runs to a fixed point:

- Constant folding at the operands' type width (signed/unsigned, 32- and
  64-bit) and constant-branch simplification
- Algebraic simplification and strength reduction: identities (`x+0`, `x*1`,
  `x&0`, `x^x`, ...), self-comparisons, multiply/divide/remainder by powers of
  two lowered to shifts and masks (with the sign-bias sequence for signed
  truncation), constants canonicalized to the right operand, `!` of a
  comparison fused into the inverted comparison
- Copy and constant propagation across basic blocks (forward must-analysis;
  entries aliasable through pointers or calls are purged)
- Common subexpression elimination, redundant load elimination and
  store-to-load forwarding (forward must-analysis; stores and calls
  invalidate loads and aliasable expressions)
- Function inlining: small direct calls are expanded in place (bounded
  recursive depth and a global growth budget), including aggregate
  arguments/returns whose copies are then scalarized
- Scalar replacement of aggregates: local structs/arrays that are never
  address-taken, passed by reference, returned, or accessed at a variable
  index are split into per-member scalar temporaries, eliminating chunk
  copies (this is what makes aggregate inlining pay off)
- Loop rotation: a top-tested loop guarded by a single comparison becomes
  bottom-tested, removing the unconditional back-jump
- Jump threading through empty labels
- Unreachable code elimination
- Dead store elimination (backward liveness; stores to static or
  address-taken variables are preserved)

At `-O1` the backend also lowers division and remainder by integer constants
to magic-number multiply sequences (high-half `imul`/`mul`, shifts and
add-back) instead of `idiv`, materializing each magic constant once per
function; pointer arithmetic with scale 1/2/4/8 becomes a single scaled
`lea`, and long multiply by 3/5/9 a one-cycle `lea` instead of `imul`.

A peephole pass runs on the final assembly at every optimization level:
compare/materialize/branch sequences fuse into compare-and-branch when the
condition temporary is dead, `lea`'d stack/data addresses and register
pointers are folded into the loads/stores that use them (dropping the address
computation and the `%r10` round-trip when dead), jumps to the next label are
removed, and `cmp $0, reg` becomes `test`.

### Register allocation

The backend performs graph-coloring register allocation (Briggs-style optimistic
coloring) over an interference graph built from liveness analysis. Copy-related
pseudoregisters are coalesced first (aggressive coalescing with the Briggs
test), so most copies disappear as self-moves; optimistic spills are chosen by
a use-frequency/degree cost heuristic. Twelve registers are allocatable
(`eax`, `ecx`, `edx`, `edi`, `esi`, `r8d`, `r9d`, `ebx`, `r12d`–`r15d`);
`r10d`/`r11d` are reserved as scratch. Callee-saved registers are saved/restored
in the prologue/epilogue, and the stack frame is kept 16-byte aligned. Values
that cannot be colored are spilled to the stack. Use `--no-regalloc` to keep
every value on the stack (useful for debugging).

### Diagnostics

Lexing and parsing errors report `file:line:column` against the original source
(gcc `-E` line markers are tracked). Semantic errors name the offending
identifier/label.


### Example source 

```C
int putchar(int c);
int print_int(int x);
int print_int_negative(int x);

int lots_of_args(int a, int b, int c, int d, int e, int f, int g, int h, int i, int j, int k, int l, int m, int n, int o) {
    return l + o;
}

int print_int(int x) {
    if (x < 0) {
        putchar(45);
        return print_int_negative(x);
    } else {
        return print_int_negative(-x);
    }
}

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

int main(void) {
    int ret = 0;
    for (int i = 0; i < 10000000; i ++) {
        ret = lots_of_args(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, ret, 13, 14, 15);
    }

    print_int(ret);
    putchar(10);

    return ret == 150000000;
}
```

## Build from source

### Prerequisites
```bash
"ocaml" {>= "4.14.0"}
"dune" {>= "3.7"}
"bisect_ppx"
"ppx_deriving"
"ppx_expect"
"ppx_inline_test"
"cmdliner"
"camlp-streams"
"re"
"odoc" {with-doc}
```

you can easily install this by OCaml package manager `opam`.

### Build

1. Clone the repo
```bash
git clone https://github.com/GEJXD/occc.git
cd occc
```

2. Create a OCaml environment by opam

since `opam switch` are pretty like `conda`, it can easily create a virtual environment.
```bash
# Create a new environment named by occc
opam switch create occc ocaml-base-compiler.5.3.0
# Optional: development tools
opam install ocaml-lsp-server odoc ocamlformat utop
# switch to new environment
opam switch occc
# install dependency
opam install . --deps-only
```

3. Build the source
```bash
dune build
```

Now the executable is in `./_build/default/bin/main.exe`. You can also run it by type `dune exec bin/main.exe`.

### Usage

```bash
SYNOPSIS
       occc [OPTION]… files

OPTIONS
       Multiple input files are compiled separately and linked together.

       -c  Stop before invoking linker (keep .o file)

       --codegen
           Run through code generation but stop before emitting assembly

       -d  Write debug dumps: AST, TACKY, pre/post-register-allocation
           assembly and DOT files of interference graphs.

       --lex
           Run the lexer (print located tokens)

       --no-regalloc
           Disable register allocation (keep every value on the stack)

       -O LEVEL
           Optimization level: 0 (none, default) or 1 (TACKY optimizations)

       -o FILE
           Place the output into FILE

       --parse
           Run the lexer and parser

       -s, -S
           Stop before assembling (keep .s file)

       -t VAL, --target=VAL (default=linux)
           Choose target platform

       --tacky
           Run the lexer, parser, and tacky generator

       --validate
           Run the lexer, parser, and semantic analysis

COMMON OPTIONS
       --help[=FMT] (default=auto)
           Show this help in format FMT. The value FMT must be one of auto,
           pager, groff or plain. With auto, the format is pager or plain
           whenever the TERM env var is dumb or undefined.``
```

example:

1. generate executable:
```bash
occc foo.c
```

2. generate assembly code:
```bash
occc -S foo.c
```

3. generate object file:
```bash
occc -c foo.c
```

4. optimize:
```bash
occc -O1 foo.c -o foo
```

5. compile and link multiple files:
```bash
occc a.c b.c -o program
```

## Testing

```bash
dune runtest
```

The suite compiles a corpus of C programs with `occc` in four modes
(`-O0`/`-O1` x register allocation / stack) and with `gcc -O0`, then compares
program output and exit status, plus unit tests for the lexer, constant
evaluator, optimizer, and semantic diagnostics.