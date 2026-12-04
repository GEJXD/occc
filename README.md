# occc

`occc` is a simple C-subset compiler based on the C17 standard, implemented in OCaml. It is based on Nora Sandler's book *Write a C Compiler*.

This project is for learning compiler, it is not intended for compiling real C projects.

## supported features

### Type system

The integer family: `char`, `signed char`, `unsigned char`, `short`,
`unsigned short`, `int`, `unsigned int`, `long`, `unsigned long`, `long long`,
`unsigned long long`, plus the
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
`(unsigned long)x` are supported. `long long` is 64-bit on this target (the same
width as `long`); `LL`/`ULL` integer suffixes are accepted.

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
- Comma Operator: `e1, e2` (evaluates `e1` for side effects, yields `e2`);
  lowest precedence, left-associative; usable in `for` headers and parenthesized
  expressions, but not where comma is a separator (arguments, declarators,
  initializers, enumerators)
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
- comma-separated declarators (`int a, b;`, `int *p, q;`, `typedef int A, B;`),
  including in `for` headers and struct members; each declarator derives its own
  type from the shared specifiers and may carry its own initializer

### unsupported features

Floating-Points, Dynamic Memory Allocation, `union`, variable-length arrays, anonymous structs/unions, flexible array members, etc.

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
- Redundant integer-conversion elimination: a truncate to the same/wider width
  becomes a copy, an extend immediately truncated back to the source width
  cancels, and same-direction extends chain into one
- Copy and constant propagation across basic blocks (forward must-analysis;
  entries aliasable through pointers or calls are purged)
- Common subexpression elimination, redundant load elimination and
  store-to-load forwarding (forward must-analysis with byte-range disjointness
  across stores and conservative invalidation across unknown calls)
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

Lexing, parsing, and semantic errors all report `file:line:column` against the
original source (gcc `-E` line markers are tracked). Semantic errors also name
the offending identifier/label.


### Example source

The following single-file tour exercises every feature listed above:

```C
/* occc feature tour: every supported feature appears at least once.
 *
 *   occc -O1 example.c -o example && ./example
 *   occc example.c -o example            # same result at -O0
 *
 * occc preprocesses with `gcc -E` but has no header support: libc functions
 * are declared by hand, and the fixed-width integer names are built in.
 * Multiple translation units are supported (`occc example.c extra.c`). */

extern int putchar(int c);

/* ---- typedefs, structs, enums ---- */

typedef int myint;
typedef int *intptr;
typedef int (*binop)(int, int);

typedef struct Point { int x; int y; } Point;        /* tag + typedef */
typedef struct Big { long a; long b; long c; } Big;  /* 24 bytes: sret return */

struct Named { Point origin; char label[8]; };       /* nested struct + array member */
struct Slot { binop op; int tag; };                  /* function-pointer member */

enum Color { RED, GREEN = 5, BLUE };                 /* named enum, explicit value */
enum { N_ELEMS = 4 };                                /* anonymous enum */

/* ---- prototypes ---- */

int add(int a, int b);
int sub(int a, int b);
int many_args(int a, int b, int c, int d, int e, int f, int g, int h);
long integer_family(void);
int promotion_demo(void);
int pointer_demo(void);
int array_demo(void);
int sum_array(int *a, int n);
int sum_row(int (*row)[3]);
int string_demo(void);
Point make_point(int x, int y);
int point_sum(Point p);
Big make_big(long x);
long big_sum(Big b);
Big shift_big(Big b);
void clear_point(Point *p);
int struct_demo(void);
int color_name(enum Color c);
int enum_demo(void);
int typedef_demo(void);
binop pick(int which);
int apply(binop f, int a, int b);
int call_holder(struct Slot *s, int a, int b);
int func_ptr_demo(void);
int expression_demo(int x, int y);
int literal_demo(void);
int control_demo(int n);
static int hidden(int x);
int storage_demo(void);
void no_op(void);
void print_long(long x);

/* ---- file-scope storage: extern, static, tentative definitions ---- */

int tentative;
extern int tentative;                                /* extern redeclaration */
static int internal_counter = 0;                     /* internal linkage */
static long g_wide = 1L << 40;                       /* constant initializer */
char g_message[] = "global";                         /* inferred array size */
char *g_ptr = "literal";                             /* address constant */
int g_arr[N_ELEMS] = {1, 2, 3, 4};                   /* enum constant as bound */
Point g_point = {7, 8};                              /* global struct initializer */
binop g_op = &add;                                   /* function address constant */

/* ---- functions ---- */

int add(int a, int b) { return a + b; }
int sub(int a, int b) { return a - b; }

int many_args(int a, int b, int c, int d, int e, int f, int g, int h) {
    return a + b + c + d + e + f + g + h;            /* stack arguments */
}

long integer_family(void) {
    char c = 'A';
    signed char sc = -3;
    unsigned char uc = 0xFF;
    short s = -1000;
    unsigned short us = 60000;
    int i = -42;
    unsigned int ui = 4000000000U;
    long int li = 1L << 40;
    unsigned long int uli = 1UL << 40;
    signed int si = 7;
    short int shi = 8;
    unsigned short int usi = 9;
    int8_t i8 = -128;
    uint8_t u8 = 255;
    int16_t i16 = -32768;
    uint16_t u16 = 65535;
    int32_t i32 = -2147483647 - 1;
    uint32_t u32 = 4294967295U;
    int64_t i64 = -9223372036854775807L - 1L;
    uint64_t u64 = 18446744073709551615UL;

    c += 1;
    sc -= 1;
    uc += 2;
    s *= 2;
    us += 1;
    i = -i;
    ui /= 2;
    li += 1L;
    uli >>= 1;
    si <<= 1;
    shi *= 2;
    usi += 1;
    i8 >>= 1;
    u8 -= 1;
    i16 += 1;
    u16 -= 1;
    i32 /= 2;
    u32 += 1U;
    i64 += 1L;
    u64 -= 1UL;

    return (long)c + (long)sc + (long)uc + (long)s + (long)us + (long)i
         + (long)ui + li + (long)uli + si + shi + usi
         + (long)i8 + (long)u8 + (long)i16 + (long)u16
         + (long)i32 + (long)u32 + i64 + (long)(u64 & 0xFFFFUL);
}

int promotion_demo(void) {
    char c = 100;
    short s = 200;
    unsigned char uc = 250;
    unsigned int u = 1U;
    long l = 2L;
    int sum = c + s;                     /* char/short operands promote to int */
    long mixed = u + l;                  /* usual arithmetic conversions */
    return sum + (int)mixed + (int)sizeof(c + c) + (int)sizeof(uc + uc);
}

int pointer_demo(void) {
    int x = 10;
    int y = 20;
    int *p = &x;
    int **pp = &p;
    void *vp = (void *)p;                /* pointer cast */
    int *back = (int *)vp;
    int arr[4] = {1, 2, 3, 4};
    int *q = arr;                        /* array-to-pointer decay */
    char *msg = "abc";
    char **spp = &msg;
    char *cp = (char *)&arr[0];
    myint m = 5;
    intptr ip = &m;

    *back = 42;
    q += 2;                              /* scaled pointer arithmetic */
    int diff = (int)(q - arr);           /* pointer difference */
    int bytes = (int)((char *)&arr[3] - cp);
    int cmp = (q > arr) && (q != 0) && (p == &x);

    *ip += 2;
    return x + y + *p + *(q - 1) + diff + bytes + cmp + **pp + **spp + m;
}

int sum_array(int *a, int n) {           /* array parameter decays to pointer */
    int s = 0;
    for (int i = 0; i < n; i++) s += a[i];
    return s;
}

int sum_row(int (*row)[3]) {             /* pointer to array parameter */
    return (*row)[0] + (*row)[1] + (*row)[2];
}

int array_demo(void) {
    int fixed[5] = {10, 20, 30, 40, 50};
    int partial[4] = {1, 2};             /* unspecified elements are zero */
    int inferred[] = {3, 4, 5};          /* size inferred from initializer */
    int matrix[2][3] = {{1, 2, 3}, {4, 5, 6}};
    int flat[2][3] = {1, 2, 3, 4, 5, 6}; /* flat brace elision */
    int *row = matrix[0];
    int (*prow)[3] = &matrix[1];         /* pointer to array */
    int *ptrs[3];                        /* array of pointers */

    ptrs[0] = &fixed[0];
    ptrs[1] = &fixed[1];
    ptrs[2] = &fixed[2];

    return sum_array(fixed, 5) + sum_array(inferred, 3)
         + sum_row(matrix + 1) + row[2] + (*prow)[0]
         + *ptrs[0] + *ptrs[1] + *ptrs[2]
         + (int)sizeof(matrix) + (int)sizeof(inferred) + partial[3];
}

int string_demo(void) {
    char literal[] = "hello";                       /* string initializes array */
    char escaped[] = "a\nb\tc\x41\101";             /* escapes */
    char *joined = "ab" "cd";                       /* adjacent concatenation */
    char *p = literal;                              /* decays to char * */
    int n = 0;
    while (p[n]) n++;
    return n + escaped[1] + escaped[3] + joined[3] + p[0];
}

Point make_point(int x, int y) { Point p = {x, y}; return p; }
int point_sum(Point p) { return p.x + p.y; }        /* small struct by value */
Big make_big(long x) { Big b = {x, x + 1, x + 2}; return b; }
long big_sum(Big b) { return b.a + b.b + b.c; }     /* large struct by value */
Big shift_big(Big b) { b.a += 10L; b.b += 20L; b.c += 30L; return b; }
void clear_point(Point *p) { p->x = 0; p->y = 0; return; }

int struct_demo(void) {
    Point a = {3, 4};
    Point b = a;                        /* by-value copy */
    struct Named n = {{1, 2}, "abc"};   /* nested brace initializer */
    struct Named n2;
    struct Named *pn = &n;
    Point pts[2] = {{5, 6}, {7, 8}};    /* array of structs */
    Point *pp = &pts[1];
    Point z = {1, 2};
    Big big = make_big(100L);
    Big moved = shift_big(big);

    b.x = 30;
    n2 = n;                             /* whole-struct assignment */
    pn->origin.x = 11;
    pn->origin.y = 12;
    pn->label[0] = 'X';
    pp->x = 50;
    clear_point(&z);

    return a.x + a.y + b.x + b.y + n.origin.x + n.origin.y
         + n.label[1] + n2.label[2] + n2.origin.x
         + pts[0].x + pts[0].y + pts[1].x + pts[1].y
         + point_sum(a) + (int)big_sum(big) + (int)big_sum(moved)
         + (int)sizeof(struct Named) + z.x + z.y;
}

int color_name(enum Color c) {
    switch (c) {
    case RED: return 0;
    case GREEN: return 1;
    case BLUE: return 2;
    default: return -1;
    }
}

int enum_demo(void) {
    enum Color c = BLUE;                /* enum type is compatible with int */
    enum { LOCAL = 10 };
    int local_arr[LOCAL] = {0};
    int s = 0;
    local_arr[LOCAL - 1] = c;
    for (int i = 0; i < LOCAL; i++) s += local_arr[i];
    return (int)c + color_name(RED) + color_name(GREEN) + color_name(BLUE)
         + color_name((enum Color)99) + RED + GREEN + BLUE + s
         + (int)sizeof(local_arr) + N_ELEMS;
}

int typedef_demo(void) {
    typedef int T;
    T a = 1;
    { typedef long T; T b = 100L; a += (int)b; }     /* inner typedef shadows */
    { int T = 3; a += T; }                          /* ordinary id shadows */
    typedef int U;
    typedef int U;                                  /* same-type redefinition */
    U u = 4;
    myint m = 5;
    Point pt = {1, 2};
    Point *ppt = &pt;
    typedef Point P2;
    P2 copy = pt;

    return a + u + m + pt.x + ppt->y + copy.x + copy.y;
}

binop pick(int which) { return which ? &add : &sub; }
int apply(binop f, int a, int b) { return f(a, b); }
int call_holder(struct Slot *s, int a, int b) { return s->op(a, b); }

int func_ptr_demo(void) {
    int (*fp)(int, int) = &add;
    int (*fp2)(int, int) = sub;         /* function designator decays */
    binop table[2];                     /* array of function pointers */
    struct Slot slot = {&add, 7};       /* function pointer member */
    binop chosen = pick(0);
    binop nullf = 0;
    void *vp = (void *)&add;
    binop back = (binop)vp;
    int r = 0;

    table[0] = &add;
    table[1] = &sub;
    r += fp(2, 3);                      /* indirect call */
    r += (*fp2)(10, 4);                 /* dereference form */
    r += apply(table[1], 6, 3);
    r += call_holder(&slot, 8, 9);
    r += chosen(1, 2);
    r += back(4, 5);
    r += (fp == &add);
    r += (fp2 != 0);                    /* null pointer constant */
    r += (nullf == 0);
    r += (int)sizeof(binop);
    return r;
}

int expression_demo(int x, int y) {
    int r = 1;
    int old;

    r = x + y;
    r = r - x;
    r = r * y;
    r = r / (x + 1);
    r = r % (y + 1);
    r = r & 0xFF;
    r = r | 0x20;
    r = r ^ 0x11;
    r = r << 2;
    r = r >> 1;
    r = (x < y) && (y >= 0);
    r = (x > y) || (y == 0);
    r = (x == y) + (x != y) + (x < y) + (x <= y) + (x > y) + (x >= y);
    r = (x > y) ? x : y;

    r += 10; r -= 5; r *= 3; r /= 2; r %= 97;
    r &= 0x7F; r |= 0x40; r ^= 0x15; r <<= 1; r >>= 1;

    r = -r;
    r = +r;
    r = ~r;
    r = !r;
    old = r++;
    old = ++r;
    old = r--;
    old = --r;
    r = (int)sizeof(r);
    r = (int)sizeof(int);
    int *p = &r;
    r = *p;
    return r + old;
}

int literal_demo(void) {
    int dec = 42;
    int hex = 0xFF;
    int oct = 010;
    int chr = 'a';
    unsigned int u = 10U;
    long l = 100000L;
    unsigned long ul = 10UL;
    unsigned long from_hex = 0xFFu;
    unsigned long lu = 0x10lu;
    char nl = '\n';
    char hexc = '\x41';
    char octc = '\101';
    char *s = "a\nb\tc\x41\101" "d";
    return dec + hex + oct + chr + (int)u + (int)l + (int)ul
         + (int)from_hex + (int)lu + nl + hexc + octc
         + s[1] + s[3] + s[7];
}

int control_demo(int n) {
    int i = 0;
    int sum = 0;
    ;                                   /* null statement */
    while (i < n) {
        i++;
        if (i % 2 == 0) continue;
        sum += i;
        if (sum > 100) break;
    }
    do {
        sum--;
    } while (sum > 50 && i < 100);
    for (int j = 0; j < 4; j++) {
        if (j == 2) continue;
        sum += j;
    }
again:
    if (i < 7) { i++; goto again; }     /* goto and labeled statement */
    switch (i) {                        /* switch with fallthrough/default */
    case 4:
        sum += 10;
        break;
    case 7:
        sum += 100;
    case 8:
        sum += 1000;
        break;
    default:
        sum += 10000;
        break;
    }
    if (sum < 0) {
        sum = 0;
    } else {
        sum += 1;
    }
    return sum;
}

static int hidden(int x) { return x * 2; }  /* internal linkage function */

int storage_demo(void) {
    extern int tentative;               /* block-scope extern */
    static int calls = 0;               /* static local storage */
    calls += 1;
    tentative = (int)sizeof(g_arr) + calls;
    internal_counter += hidden(2);
    g_wide += (long)tentative;
    g_arr[tentative % N_ELEMS] = hidden(tentative);
    g_point.x = tentative;
    g_point.y = (int)(g_wide & 0xFFL);
    g_ptr = g_message;
    if (g_op != 0) tentative = g_op(g_point.x, g_point.y);
    return tentative + internal_counter + (int)(g_wide & 0xFFL)
         + g_arr[N_ELEMS - 1] + g_point.x + g_point.y
         + g_message[2] + g_ptr[3];
}

void no_op(void) { return; }

void print_long(long x) {
    char buf[24];
    int n = 0;
    unsigned long m;
    if (x < 0) {
        putchar('-');
        m = (unsigned long)(-(x + 1L)) + 1UL;
    } else {
        m = (unsigned long)x;
    }
    do {
        buf[n] = (char)(m % 10UL) + '0';
        n++;
        m /= 10UL;
    } while (m != 0);
    while (n > 0) {
        n--;
        putchar(buf[n]);
    }
}

int main(void) {
    long total = 0;
    no_op();
    total += integer_family();
    total += promotion_demo();
    total += pointer_demo();
    total += array_demo();
    total += string_demo();
    total += struct_demo();
    total += enum_demo();
    total += typedef_demo();
    total += func_ptr_demo();
    total += expression_demo(5, 3);
    total += literal_demo();
    total += control_demo(5);
    total += storage_demo();
    total += storage_demo();
    total += many_args(1, 2, 3, 4, 5, 6, 7, 8);
    print_long(total);
    putchar('\n');
    return 0;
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

       -t VAL, --target=VAL (default: auto-detect via uname)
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

## Benchmark

```bash
dune exec bench/bench.exe -- [trials]   # default 5 trials
```

The benchmark compares `O0/regs`, `O1/regs`, `O1/ssa` (`-O1 --ssa`), and
`gcc -O2`. Each kernel returns a checksum byte, and the harness compares
the exit status from each occc mode with GCC's. It reports two metrics:

- **asm-insns** — static instruction count of the emitted assembly (deterministic);
- **best-ms** — best-of-N wall-clock runtime, with speedup relative to `O0/regs`.

Compare `O1/regs` and `O1/ssa` to measure the additional effect of SSA.
`sccp_loop_flag` and `sccp_fixed_divisor` exercise loop-carried constants.
`gvn_commuted_division` exercises reuse of a division across basic blocks
when its numerator is written with reversed XOR operands.

### Measured performance

Both compiler revisions ran the same eight kernels on an Intel i9-11980HK,
pinned to one logical CPU, with GCC 16.2.1 as the reference. Times are the
median of three rounds, taking the fastest of ten process runs per round.
All checksums matched GCC's. **Before** is `ddc637ae22`; **after** is
`1dcaf43198`.

| Kernel | Before `O1/ssa` (ms) | After `O1/regs` (ms) | After `O1/ssa` (ms) | `gcc -O2` (ms) |
|---|---:|---:|---:|---:|
| `loop_sum` | 9.03 | 8.96 | 9.31 | 7.37 |
| `fib` | 2.88 | 2.85 | 2.88 | 1.13 |
| `collatz` | 23.29 | 23.02 | 23.21 | 10.43 |
| `array` | 10.05 | 10.09 | 7.91 | 4.71 |
| `nested` | 9.42 | 9.41 | 9.31 | 7.78 |
| `sccp_loop_flag` | 4.13 | 5.24 | 4.06 | 3.49 |
| `sccp_fixed_divisor` | 31.28 | 41.21 | 31.28 | 29.24 |
| `gvn_commuted_division` | 27.20 | 40.81 | 27.19 | 26.93 |

`array` had the largest gain: the new SSA pipeline cut its runtime by 21.3%.
`loop_sum` took 3.1% longer, and the other six kernels changed by less than 2%.
GCC was faster on all eight, with the smallest gap on `gvn_commuted_division`
and the largest on `fib`.

### Individual pass impact

These are separate measurements using the same timing method. One pass at a
time was disabled in a temporary build; `adjacent access` and `branch join`
are standalone probes. For SSA cleanup, SCCP's branch rewriting was also
disabled to keep phi predecessors consistent.

| Pass | Workload | Off (ms) | On (ms) | `gcc -O2` (ms) | Observed change |
|---|---|---:|---:|---:|---|
| Value range propagation | `array` | 9.94 | 7.81 | 4.63 | Proves `i + 1` nonnegative and replaces `% 1024` with `& 1023`. |
| Scalar induction reduction | `nested` | 9.32 | 9.21 | 7.75 | Replaces the inner-loop multiply with an addition. |
| Scalar induction reduction | `loop_sum` | 8.91 | 9.22 | 7.29 | Replaces a cheap `lea` and adds a loop-carried update. |
| Byte-range alias analysis | Adjacent access | 6.76 | 6.76 | 6.77 | Removes one load per iteration without a measurable runtime change. |
| Partial redundancy elimination | Branch join | 9.94 | 9.24 | 6.57 | Reduces the reuse path from four multiplies to two. |
| SSA cleanup | `sccp_loop_flag` | 4.16 | 4.03 | 3.51 | Removes one phi before lowering, but produces identical assembly; the timing difference is noise. |
