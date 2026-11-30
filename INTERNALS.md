# occc 编译器内部详解

> 这是一份面向**学习者**的文档：用通俗的语言，从头到尾讲清楚 occc 这个 C 子集编译器
> 实现了什么、每一阶段在做什么、优化是怎么做的、各种功能是如何落地的。
> 建议配合源码一起读：每一节都标注了对应的文件，方便你跳进去对照。
>
> 阅读前提：会一点 C，知道“编译器把源码变成可执行程序”这件事即可。
> 不需要提前懂编译原理——文中会解释每个术语。

---

## 目录

0. [全景：编译器在做什么](#0-全景编译器在做什么)
1. [词法分析：把字符流变成单词](#1-词法分析把字符流变成单词)
2. [语法分析：把单词变成树](#2-语法分析把单词变成树)
3. [语义分析：查名字、查类型](#3-语义分析查名字查类型)
4. [中间表示 TACKY：把树拍平成指令](#4-中间表示-tacky把树拍平成指令)
5. [优化管线：让指令更少更快](#5-优化管线让指令更少更快)
6. [代码生成：翻译成 x86-64 汇编](#6-代码生成翻译成-x86-64-汇编)
7. [寄存器分配：图着色](#7-寄存器分配图着色)
8. [后端收尾：落到真实机器约束](#8-后端收尾落到真实机器约束)
9. [状态管理：显式 Context，没有全局变量](#9-状态管理显式-context没有全局变量)
10. [诊断与命令行](#10-诊断与命令行)
11. [测试：怎么保证没写错](#11-测试怎么保证没写错)
12. [学习路径与动手实验](#12-学习路径与动手实验)
- [附录 A：关键数据结构速查](#附录-a关键数据结构速查)
- [附录 B：支持与不支持的 C 特性](#附录-b支持与不支持的-c-特性)

---

## 0. 全景：编译器在做什么

编译器的任务：把一段 C 源码，变成一个能在你机器上跑的可执行程序。
这件事被拆成一条**流水线**，每一阶段只做一件事，前一阶段的输出是后一阶段的输入。
这样拆的好处是：每一阶段都可以单独测试、单独优化、单独读懂。

occc 的流水线如下（对应 `lib/compile.ml`）：

```mermaid
flowchart TD
    SRC["C 源码 (.c)"] --> PRE["gcc -E 预处理<br/>(展开宏/头文件, 仅驱动层)"]
    PRE --> LEX["词法分析 Lexer<br/>字符流 → 单词(token)流"]
    LEX --> PARSE["语法分析 Parser<br/>token 流 → 抽象语法树 AST"]
    PARSE --> RESOLVE["名字解析 Resolve<br/>给每个变量/标签唯一名字, 查作用域"]
    RESOLVE --> TYPE["类型检查 Typecheck<br/>查类型, 插入隐式转换"]
    TYPE --> LABEL["循环/switch 标注 Label_loops<br/>给循环编号, 收集 case"]
    LABEL --> TACKY["TACKY 生成 Tacky_gen<br/>AST → 三地址中间指令"]
    TACKY --> OPT["TACKY 优化 Tacky_opt (-O1)<br/>折叠/传播/消除/内联/标量化"]
    OPT --> CODEGEN["代码生成 Codegen<br/>TACKY → 汇编 IR (含伪寄存器)"]
    CODEGEN --> REGALLOC["寄存器分配 Regalloc<br/>伪寄存器 → 硬件寄存器/溢出"]
    REGALLOC --> REPLACE["Replace_pseudos<br/>剩下的伪寄存器 → 栈槽"]
    REPLACE --> FIXUP["Instruction_fixup<br/>满足 x86 指令约束"]
    FIXUP --> PEEPHOLE["Peephole 窥孔优化<br/>局部指令合并/化简"]
    PEEPHOLE --> FRAME["layout_frame<br/>计算栈帧大小, 对齐"]
    FRAME --> EMIT["Emit<br/>汇编 IR → .s 文本"]
    EMIT --> GCC["gcc 汇编+链接 → 可执行文件"]
```

两个要点：

- **occc 自己不做预处理**。驱动层（`lib/driver.ml`）先调用 `gcc -E` 把宏和 `#include`
  展开成 `.i` 文件，再交给 occc。所以 occc 专注“真正的编译”，不重复造预处理轮子。
  词法分析会跟踪 `gcc -E` 留下的行号标记（`# 行号 "文件名"`），让报错能指回**原始源码**。
- **最后一步汇编/链接也交给 gcc**。occc 产出 `.s` 汇编文本，由 gcc 变成 `.o` / 可执行文件。
  这也是为什么测试能直接拿 gcc 当“参考答案”做对比（见第 11 节）。

### 模块地图

| 文件 | 职责 |
|---|---|
| `lib/lexer.ml`, `tokens.ml`, `tok_stream.ml` | 词法分析、token 定义、token 流 |
| `lib/parser.ml`, `ast.ml` | 语法分析、AST 定义 |
| `lib/semantic_analysis/resolve.ml` | 名字解析 / 作用域 |
| `lib/semantic_analysis/typecheck.ml` | 类型检查 / 隐式转换 |
| `lib/semantic_analysis/label_loops.ml` | 循环编号 / switch case 收集 |
| `lib/types.ml`, `symbols.ml` | 类型系统、符号表 |
| `lib/const_eval.ml` | 常量表达式求值 |
| `lib/tacky.ml`, `tacky_gen.ml` | 中间表示定义、AST→TACKY |
| `lib/tacky_opt.ml` | TACKY 优化管线 |
| `lib/backend/codegen.ml` | TACKY→汇编 IR |
| `lib/backend/regalloc.ml` | 图着色寄存器分配 |
| `lib/backend/replace_pseudos.ml` | 伪寄存器→栈槽 |
| `lib/backend/instruction_fixup.ml` | 指令合法化 + 栈帧布局 |
| `lib/backend/peephole.ml` | 窥孔优化 |
| `lib/emit.ml` | 汇编 IR→文本 |
| `lib/context.ml`, `settings.ml`, `unique_ids.ml` | 显式编译上下文 / 选项 / 唯一名 |
| `lib/compile.ml`, `driver.ml`, `bin/main.ml` | 流水线 / 文件编排 / CLI |
| `lib/ast_print.ml`, `tacky_print.ml` | 调试打印 |
| `test/test_occc.ml` | 差分 + 单元测试 |

下面逐阶段展开。

---

## 1. 词法分析：把字符流变成单词

**文件**：`lib/lexer.ml`、`lib/tokens.ml`、`lib/tok_stream.ml`

### 它在解决什么问题

源码本质是一串字符：`i`, `n`, `t`, ` `, `x`, ` `, `=`, ` `, `1`, `;` …
编译器不想一个字符一个字符地处理，而是先把它们**分组**成有意义的“单词”（token）：
`KWInt`（关键字 int）、`Identifier "x"`、`EqualSign`、`Constant(1, Int)`、`Semicolon`。
这一步叫**词法分析**（lexing / scanning）。

### 怎么实现的

`lexer.ml` 是一个手写的扫描器，维护一个位置指针 `i`、当前行号 `lnum`、行首偏移 `bol`，
然后一个字符一个字符地看（`cur ()` 看当前字符，`at k` 往前看 k 个）：

- **空白与注释**：跳过空格/制表符/换行；遇到 `//` 跳到行尾，遇到 `/* ... */` 跳到 `*/`。
  换行时更新行号——这就是报错能给出正确行号的基础。
- **标识符与关键字**：读一串字母/数字/下划线，再用 `keyword_of_string` 查关键字：
  是 `int`/`return`/`if`… 就发关键字 token，否则发 `Identifier`。
  `int8_t`/`uint64_t` 这类定宽名字也在这张表里，直接映射成对应类型（所以**不需要 `#include <stdint.h>`**）。
- **整数字面量**：识别十进制 / `0x` 十六进制 / `0` 开头八进制，累加出 64 位数值，
  再读后缀 `u`/`l`/`ll` 组合，按 **C17 规则**选类型（见下）。
- **字符/字符串字面量**：处理转义 `\n`、`\x41`、`\101` 等；字符串支持相邻拼接 `"ab" "cd"`。
- **标点/运算符**：`+ - * / % = == != <= << >> && || ++ -- -> . , ; ( ) { } [ ]` 等，
  尽量贪心匹配最长的（先试 `==` 再试 `=`）。

每个 token 都带上**源码位置**（`Tokens.located = { token; pos }`），位置里有文件名、行号、列号。
`tok_stream.ml` 把这些 token 包成一个只能向前读的流，提供 `peek`（看下一个）、`take_token`（消费）、
`position`（上一个消费的位置）、`next_position`（下一个的位置）——语法分析靠它报错定位。

### 整数字面量的类型选择（一个容易错的细节）

C 规定字面量的类型是“第一个装得下它的候选类型”，且**十进制无 `u` 后缀绝不选无符号**。
`constant_type ~base ~has_u ~n_l` 实现了这张候选表，例如：

| 后缀 | 进制 | 候选类型（按序） |
|---|---|---|
| 无 | 十进制 | int → long → long long |
| 无 | 十六/八进制 | int → uint → long → ulong → long long → ulong long |
| `u` | 任意 | uint → ulong → ulong long |
| `l` | 十进制 | long → long long |
| `ll` | 十进制 | long long |
| `ull` | 任意 | ulong long |

`fits_type` 判断数值是否在该类型范围内。比如 `9223372036854775808`（2^63）十进制无后缀，
所有候选都是带符号 64 位、装不下，于是报错——这和 gcc 的行为一致。

> **学习提示**：词法分析是整条流水线里最“机械”的一环，适合第一个读。
> 试着给 `lexer.ml` 加一个新关键字或新运算符，看看 token 表怎么改。

---

## 2. 语法分析：把单词变成树

**文件**：`lib/parser.ml`、`lib/ast.ml`

### 它在解决什么问题

token 流是“平”的：`int x = 1 + 2 * 3 ;`。但语言有**结构**：`1 + 2 * 3` 里乘法要先算，
`x = ...` 是赋值，整体是一个声明。语法分析（parsing）把平铺的 token 组织成一棵**抽象语法树**（AST），
让结构显式化：

```
VarDecl x
└── init: Binary(+)
          ├── Constant 1
          └── Binary(*)
              ├── Constant 2
              └── Constant 3
```

AST 的节点类型定义在 `ast.ml`：表达式 `exp`（常量、变量、二元、一元、赋值、条件、函数调用、
逗号、自增自增、取址、解引用、成员访问、sizeof…）、语句 `statement`（return/if/while/for/switch/
goto/label/compound…）、声明 `declaration`（变量/函数/struct/typedef/enum）。
**每个节点都带源码位置 `loc`**——这是后来语义错误能报 `文件:行:列` 的关键。

### 怎么实现的：递归下降 + 优先级攀爬

occc 用**递归下降**（recursive descent）：每种语法结构写一个函数，函数之间互相调用，
调用关系天然对应语法的嵌套关系。比如“解析声明”会调“解析声明符”，“解析表达式”会调“解析因子”。

表达式用的是**优先级攀爬**（precedence climbing，`parse_exp ctx min_prec`）：
先解析一个“因子”（最紧的单元：字面量、变量、括号、一元运算、后缀），
然后看下一个运算符的优先级，只要 ≥ 当前最小优先级就把它和右边结合进来，循环往复。
`get_precedence` 给出优先级表（乘除 50 > 加减 45 > 移位 40 > 比较 35 > … > 赋值 1 > **逗号 0**）。
赋值右结合、逗号左结合等细节都在这个循环里处理。这样一套机制就优雅地处理了所有优先级与结合性。

### 几个值得理解的实现细节

- **“lexer hack”（typedef 名字问题）**：C 里 `T * x;` 到底是“乘法表达式”还是“声明一个指针变量”？
  取决于 `T` 是不是 typedef 名。parser 维护一个 typedef/枚举常量环境（带作用域栈），
  解析时据此区分类型名和普通标识符。这就是为什么词法/语法分析需要一点“语义”信息。
- **声明符树**：`int (*f[3])(int)` 这种复杂声明，先解析成一棵声明符树
  （`DPointer`/`DArray`/`DFun`/`DParen`），再由 `process_declarator` 从内向外把类型“裹”上去，
  得到最终类型并提取名字。指针前缀裹一层 `Pointer`，数组/函数后缀派生 `Array`/`FunType`。
- **逗号声明 vs 逗号运算符**：`int a, b;` 的逗号是**分隔符**（一个 specifier 列表带多个声明符），
  `a = (b, c)` 的逗号是**运算符**。parser 用“最小优先级”区分：在实参、初始化器、数组维度、
  枚举值这些“逗号是分隔符”的上下文用 `min_prec 1`（不含逗号运算符）；在 for 头、括号、
  语句表达式里用 `min_prec 0`（允许逗号运算符）。
- **错误恢复**：occc 遇到语法错误就抛 `ParserError`（带位置），不做复杂恢复——
  对学习编译器来说“第一个错误就停下”足够清晰。

> **学习提示**：优先级攀爬是本章精华。拿 `1+2*3` 和 `a=b=c` 在纸上模拟 `parse_exp` 的循环，
> 你会彻底理解优先级和结合性是怎么不用写十几层函数就搞定的。

---

## 3. 语义分析：查名字、查类型

**文件**：`lib/semantic_analysis/{resolve,typecheck,label_loops}.ml`、`lib/symbols.ml`、`lib/types.ml`、`lib/const_eval.ml`

AST 结构正确，但还不“合法”：变量可能没声明、类型可能不匹配、`break` 可能不在循环里。
语义分析就是查这些规则。occc 把它拆成三个子阶段。

### 3.1 名字解析 Resolve

**问题**：C 有作用域。内层 `int x;` 会遮蔽外层 `x`；不同函数里的 `x` 互不相干；
`goto` 的标签是函数作用域。后端不想处理这些重名，所以**先给每个名字一个全局唯一的内部名字**。

`resolve.ml` 维护一个“标识符映射”（`id_map`：源名字 → `{unique_name; 是否当前块; 是否有链接}`），
进入新块时复制一份并把“当前块”标记清掉（实现遮蔽），离开时恢复。
遇到声明就生成唯一名（`Unique_ids.make_named_temporary`，如 `x.1`），遇到使用就查表替换。
同时检查：未声明变量、重复声明、`&` 必须作用于左值、`++/--` 必须作用于可修改左值、
标签重复/未定义、函数不能嵌套定义等。

**符号表** `symbols.ml` 记录每个名字的**类型**和**属性**：
- `LocalAttr`：普通局部变量（自动存储期）。
- `StaticAttr {init; global}`：静态/全局变量，带初始化信息（`Tentative`/`Initial`/`NoInitializer`/`AggregateInit`）。
- `FunAttr {defined; global; stack_frame_size}`：函数，是否已定义、是否全局、栈帧大小。
- 还有一张“取址表”：哪些变量被 `&` 取过地址——**取址的变量必须住在内存里，不能放寄存器**
  （因为指针可能随时读写它），这条信息贯穿后端。

### 3.2 类型检查 Typecheck

**问题**：C 是静态类型语言，运算有严格的类型规则。`char + short` 要先**整型提升**成 `int`；
`int + long` 要按** usual arithmetic conversions** 统一到 `long`；赋值/返回/传参/条件分支要**隐式转换**。

`types.ml` 定义类型：`Char/SChar/UChar/Short/UShort/Int/UInt/Long/ULong/LLong/ULLong/
Pointer/Array/Structure/Void/FunType`。在本 x86-64 目标上宽度为：
char=1, short=2, int=4, long=8, long long=8, 指针=8。`long` 与 `long long` 同宽但是**不同类型**。
结构体布局（成员偏移、大小、对齐）按 System V 规则计算并登记在类型表里。

`typecheck.ml` 自底向上给每个表达式算类型（`get_type`），并在需要的地方**插入显式 `Cast` 节点**：
- `promote`：比 int 窄的提升到 int。
- `common_type`：同宽看符号（无符号赢），不同宽取更宽。
- 指针算术：`p + n` 的 n 转成 long，结果仍是 `Pointer`；`p - q` 得 long；禁止两个指针相加、
  禁止 void*/函数指针算术。
- 赋值/返回/传参：`convert_to` 把右边转成左边类型。
- 条件表达式 `?:`：两分支取公共类型（指针需兼容）。
- 检查：解引用必须是指针、`&` 必须左值、switch 条件必须整型、case 必须整型常量、
  数组/结构体不能赋值、void 变量/参数非法、不完整类型不能 sizeof/实例化……

这些 `Cast` 节点后面会被 TACKY 生成翻译成具体的“符号扩展/零扩展/截断”指令。
**把隐式转换显式化**是编译器的常见手法：前端把规则算清楚，后端只管照做。

### 3.3 常量求值 Const_eval

`const_eval.ml` 在**编译期**算出整型常量表达式的值：case 标签、静态初始化器、数组维度、
枚举值都必须是常量。它按操作数的 C 类型做运算（提升、公共类型、按宽度回绕），
并对未定义行为（除零、越界移位）返回 `None`。`sizeof` 不求值操作数，只取类型大小。
优化阶段的常量折叠也复用它，保证“折叠结果”和“C 语义”完全一致。

### 3.4 循环 / switch 标注 Label_loops

`label_loops.ml` 给每个 `while/do/for/switch` 一个唯一 id，并把 `break`/`continue`
绑定到最近的循环/switch（生成目标标签名）。对 switch，它收集所有 case 的**归一化值**
（转成 switch 条件的类型，所以 `unsigned` 条件下 `case -1` 变成 `4294967295`），
检查重复 case，并把 `Case/Default` 节点重写成普通 `Label`。这样后端只需处理“比较+跳转”，
不用懂 switch 语法。

> **学习提示**：语义分析是“规则最多”的一环。读 `typecheck.ml` 时盯住 `Cast` 是在哪里、
> 为什么被插入的——理解了它，就理解了 C 的类型转换规则如何变成机器指令。

---

## 4. 中间表示 TACKY：把树拍平成指令

**文件**：`lib/tacky.ml`、`lib/tacky_gen.ml`

### 为什么需要中间表示

AST 是“树”，贴近源码；机器指令是“线性”的。直接在树上生成汇编会很痛苦
（表达式嵌套、求值顺序、临时值管理）。所以先降到一种**简单的线性中间表示**（IR）：
occc 用的是 **TACKY**——一种**三地址码**（每条指令最多两个源、一个目的，形如 `dst = src1 op src2`）。

TACKY 指令（`tacky.ml`）：
`Copy`、`Unary`、`Binary`、`SignExtend/ZeroExtend/Truncate`（转换）、
`AddrOf`（取址）、`Load/Store`（解引用读写）、`AddPtr`（指针加法，带 scale）、
`Jump/JumpIfZero/JumpIfNotZero/Label`（控制流）、`FunCall`、`Return`。
值（`tacky_val`）只有两种：`Constant(值, 类型)` 或 `Var(名字)`。变量类型存在符号表里。

三地址码的好处：**临时值显式化**（每个中间结果一个临时变量）、**控制流显式化**（全是跳转+标签），
优化和代码生成都变得简单规整。

### 怎么生成的

`tacky_gen.ml` 递归遍历 AST，把每个表达式翻译成“一串指令 + 一个存放结果的值”。例如：

- `a + b * c`：先 emit `b*c` 到临时 t1，再 emit `a+t1` 到 t2，返回 t2。
- `Cast`：按源/目的宽度生成 `Truncate`（变窄）、`SignExtend`（变宽且源带符号）、
  `ZeroExtend`（变宽且源无符号）；同宽直接 `Copy`。
- 数组下标 `a[i]`：降级成 `*(a + i)`，即 `AddPtr{ptr=a; index=i; scale=元素大小}` 再 `Load`。
- 结构体成员 `s.x`：算出成员偏移，`AddPtr` 到成员地址再 `Load/Store`。
- `&&`/`||`：用短路跳转实现（先算左，为假/真就跳过右边）。
- `?:`：条件跳转 + 两个分支 + 汇合标签。
- 循环/switch：用 Label_loops 给的 id 生成标签与跳转。
- 函数调用：把实参求值成值列表，发 `FunCall`。
- 静态/全局变量：从符号表的初始化信息生成 `StaticVariable` 顶层项（标量值/零填充/地址重定位）。

每个临时变量都登记进符号表（带类型），后端才能知道它的宽度。

> **学习提示**：用 `occc --tacky -d foo.c` 可以看到 TACKY 调试输出（`foo.debug.tacky`）。
> 对照源码看 `a+b*c`、`if`、`for` 各变成了哪些指令，是理解 IR 最快的方式。

---

## 5. 优化管线：让指令更少更快

**文件**：`lib/tacky_opt.ml`（`-O1` 开启）

### 总体策略：纯函数 pass + 不动点

每个优化是一个**纯函数**：`指令列表 → 指令列表`，不改全局状态。
`optimize_body` 把一串 pass 依次跑一遍，如果结果和输入不同就**再跑一遍**，直到不再变化
（**不动点**）。这样“一个优化暴露出另一个优化的机会”会被反复榨干。顺序是：

```
fold_constants → simplify_algebra → propagate_copies → eliminate_redundant
→ rotate_loops → thread_jumps → eliminate_unreachable → eliminate_dead_stores
```

`optimize_program` 先在程序级做**函数内联**，再对每个函数做**聚合标量化**，然后跑 `optimize_body`。

下面逐个讲“它优化了什么、算法是什么”。

### 5.1 常量折叠 fold_constants

把操作数都是常量的 `Binary/Unary` 直接在编译期算出来（复用 `Const_eval`，保证 C 语义），
变成 `Copy 常量`。常量条件的跳转也化简（恒真/恒假分支直接变无条件跳转或删除）。
例：`2+3*4` → `14`。

### 5.2 代数化简 + 强度削减 simplify_algebra

用代数恒等式把指令变便宜：
- 恒等：`x+0→x`、`x*1→x`、`x*0→0`、`x&0→0`、`x^x→0`、`x-x→0`、`x==x→1`…
- **强度削减**：`x*8 → x<<3`；无符号 `x/4 → x>>2`、`x%8 → x&7`；
  带符号除法/模 2 的幂用“加偏置再算术移位”序列保证向零取整。
- 常量规范化到右操作数（让后端发 `cmp $imm, reg`）；`!` 作用于比较结果时直接反转比较。
- **冗余转换消除**：截断到同宽/更宽→copy；扩展后立刻截断回源宽度→抵消；同方向扩展链→合并。

### 5.3 拷贝/常量传播 propagate_copies

**前向 must 数据流分析**。维护一张“变量 → 值”的映射，记录“到达此处**必然**成立的拷贝/常量”。
- 遇到 `Copy a→b` 就记下 `b=a`；后面用到 `b` 就替换成 `a`。
- 控制流汇合处取**交集**（两条路径都成立才保留）——所以冲突的赋值不会被错误传播。
- 定义会“杀死”旧映射；**函数调用和指针写**会清空所有“可能被别名修改”的条目
  （静态变量、取址变量），保证正确性。

“must”意味着保守但安全：只在确定时替换。这是传播类优化的标准做法。

### 5.4 CSE / 冗余加载消除 / store-to-load 转发 eliminate_redundant

同样是前向 must 分析，但跟踪的是“表达式”：
- **公共子表达式消除（CSE）**：`x+y` 算过且 x、y 没变，再遇到 `x+y` 就复用之前的结果。
- **冗余加载消除**：`*p` 读过且没有写/调用打断，再读 `*p` 复用。
- **store-to-load 转发**：刚 `*p = v`，紧接着读 `*p` 直接用 `v`。
- 任何 `Store`/`FunCall` 都会使加载和“含可别名变量的表达式”失效。

### 5.5 循环旋转 rotate_loops

把“先判断后执行”（top-tested）的循环改写成“先执行后判断”（bottom-tested），
省掉循环底部那条无条件跳回。前提是循环由单个比较守卫、且条件临时变量不在别处用。
减少每次迭代一条跳转。

### 5.6 跳转线程 thread_jumps

如果一个标签的块“只是又跳到另一个标签”，就把指向它的跳转直接改指向最终目标，
跳过空中转。循环到不动点可穿过链式空标签。

### 5.7 不可达消除 eliminate_unreachable

无条件 `Jump`/`Return` 之后、下一个 `Label` 之前的代码永远执行不到，删掉；
没人引用的标签也删掉。

### 5.8 死 store 消除 eliminate_dead_stores

**后向活跃性分析**：从后往前算每个变量“之后还会不会被读”。
一个对局部变量的赋值如果之后没人读，就是死 store，删掉。
但**静态变量**（函数外可见）和**取址变量**（可能被指针读）的写永远保留。

### 5.9 函数内联 inline_functions（程序级）

把“小的、直接调用的”函数体展开到调用点，省掉调用开销，并暴露更多跨函数优化机会。
有递归深度上限和全局增长预算，防止代码爆炸。聚合参数/返回值的拷贝展开后会被标量化清理。

### 5.10 聚合标量化 scalar_replace_aggregates（SRA）

一个**不逃逸**的局部结构体/数组（没被取址、没按引用传、没返回、没变下标访问），
如果只按常量偏移访问，就把它**拆成每个成员一个标量伪变量**。
于是“整块拷贝”变成“逐成员拷贝”，再被传播/CSE/死 store 清理掉——这是让聚合内联真正划算的关键。

> **学习提示**：数据流分析（传播/CSE/活跃性）是优化的核心思想。
> 抓住一个统一框架：“定义集合/映射 → 沿控制流转移 → 汇合处 meet（交/并）→ 迭代到不动点”。
> 前向 must 用交集，后向活跃性用并集。理解这一个框架，半数优化就通了。

---

## 6. 代码生成：翻译成 x86-64 汇编

**文件**：`lib/backend/codegen.ml`、`lib/assembly.ml`

### 汇编 IR

`assembly.ml` 定义了一套**贴近 x86-64 但更规整**的 IR：操作数有 `Imm`（立即数）、`Reg`（硬件寄存器）、
`Pseudo`（伪寄存器，待分配）、`Stack`（栈槽）、`Data`（静态符号）、`Mem`（寄存器间接）、`GotPCRel`（GOT 加载）。
指令有 `Mov/Unary/Binary/Cmp/Jmp/JmpCC/SetCC/Idiv/Div/Cdq/Test/MulHigh/UMulHigh/
SignExtend/ZeroExtend/Lea/LeaIndexed/AllocateStack/Push/Call/CallIndirect/Ret` 等。
操作数带宽度 `Byte/Word/Longword/Quadword`（1/2/4/8 字节）。

codegen 把每条 TACKY 指令翻译成若干条汇编 IR 指令，伪寄存器代替真实寄存器
（寄存器分配是后面的独立阶段）。

### System V 调用约定（本目标的核心规则）

- **整型参数**依次用 `RDI, RSI, RDX, RCX, R8, R9` 六个寄存器；超出或一旦有参数上栈，后续全上栈。
- **返回值**放 `RAX`（两个 eightbyte 的结构体用 `RAX:RDX`）。
- **结构体**按“integer eightbyte”（每 8 字节一组）传递：≤16 字节用 1–2 个寄存器；
  >16 字节走栈，返回时用一个**隐藏的 sret 指针**（调用方在 RDI 传入一块内存，被调方把结果写进去）。
  `assign_args` 计算每个参数/形参放寄存器还是栈偏移；`load/store_struct_eightbyte`、`copy_chunks`
  用 `lea + 偏移 + Mov` 逐块搬运结构体字节。
- **栈对齐**：调用前栈必须 16 字节对齐（`AllocateStack` 时算好 padding）。
- **栈帧**：局部变量相对 `RBP` 负偏移；`layout_frame_program` 最后统一计算帧大小并 16 对齐。

### 两个漂亮的后端优化

- **magic 除法**：除以/模一个**常量**时，不用慢的 `idiv`，改用“乘一个魔数取高位 + 移位 + 修正”
  序列（`MulHigh/UMulHigh`）。带符号/无符号、2 的幂各有专门处理。魔数每个函数只物化一次
  （放进一个伪寄存器，由分配器尽量留在寄存器里）。
- **lea 寻址**：指针算术 scale 为 1/2/4/8 时合成一条带缩放的 `lea`；
  乘 3/5/9 用一条 `lea` 代替 `imul`。`AddPtr` 常量偏移降级成普通加法，再由 peephole 折进 `lea`。

> **学习提示**：调用约定是后端最容易出错的地方。拿一个带结构体参数/返回值的函数，
> 用 `occc -S -d` 看 `.s`，对照 System V ABI 文档数寄存器、看 sret，会非常清楚。

---

## 7. 寄存器分配：图着色

**文件**：`lib/backend/regalloc.ml`

### 问题

机器只有少量寄存器，但程序有任意多“变量”（伪寄存器）。要把尽量多的伪寄存器放进寄存器，
放不下的**溢出**到栈。经典方法是**图着色**：

1. **活跃性分析**（后向数据流）：算出每个程序点哪些变量“之后还要用”。
2. **建干涉图**：两个变量若在同一时刻都活跃，它们**干涉**（不能共用一个寄存器），连一条边。
   硬件寄存器也作为节点（预先着色）。
3. **合并（coalesce）**：拷贝相关的两个伪寄存器若不相干涉，就合并成一个，
   让 `mov a, b` 变成自移动从而被删掉。occc 用 **Briggs  aggressive coalescing**（保守测试，避免引入溢出）。
4. **着色**：可用寄存器数 k=12。用 **Briggs 乐观着色**：
   - simplify：度数 < k 的节点压栈（它总能着色）；
   - 度数 ≥ k 的节点**乐观**压栈（寄望邻居用不满 k 种颜色）；
   - select：逆序弹栈上色；若邻居真用满了 k 色，则该节点**溢出**（留给 Replace_pseudos 上栈）。
   溢出代价用“使用/定义频率”估计，优先溢出便宜的。
5. **重写**：把着色成功的伪寄存器换成硬件寄存器，合并的用并查集统一名字。

### 寄存器约定

- 可分配（12 个）：`AX CX DX DI SI R8 R9 BX R12 R13 R14 R15`。
- `R10/R11` 保留作 fixup 的scratch，不参与分配。
- `BX R12–R15` 是**被调用者保存**：函数若用到，必须在_prologue/epilogue 保存/恢复
  （`used_callee_saved` 检测，emit 生成 push/pop）。
- 静态变量、取址变量不进寄存器（必须在内存）。

`-d` 会导出干涉图的 DOT 文件，可用 graphviz 可视化——调试分配器非常直观。
`--no-regalloc` 可跳过分配、全部上栈，方便对比调试。

> **学习提示**：图着色是“把抽象约束变成图问题”的典范。先彻底搞懂活跃性（一个变量什么时候“活着”），
> 干涉图和 Briggs 算法就水到渠成。导出一张 DOT 图看看，比读代码更直观。

---

## 8. 后端收尾：落到真实机器约束

寄存器分配后还有几步，把“理想 IR”变成“合法、高效的真实汇编”。

### 8.1 Replace_pseudos（伪寄存器 → 栈槽）

**文件**：`lib/backend/replace_pseudos.ml`
分配器溢出的、以及没被分配的伪寄存器，在这里换成**栈槽**。
按变量类型的大小/对齐计算负偏移（`Rounding.round_away_from_zero`），用持久化映射记录
“伪名 → 偏移”，保证同一变量始终同一槽。静态变量换成 `Data` 符号。最后把帧大小写回符号表。

### 8.2 Instruction_fixup（指令合法化）

**文件**：`lib/backend/instruction_fixup.ml`
x86 有很多“不能这么写”的约束，这里统一修正：
- 删自移动 `mov r, r`。
- **内存到内存**的 mov 不行 → 经 scratch 寄存器中转。
- 立即数超出该宽度可编码范围 → 先 mov 进寄存器。
- `SignExtend/ZeroExtend` 降级成 `Movsx/Movzx`（目的必须寄存器、源不能立即数，必要时经 scratch）；
  32→64 零扩展利用“写 32 位寄存器自动清零高 32 位”的特性直接用 mov。
- `Idiv/Div` 前补 `Cdq`（符号扩展 AX→DX:AX）；除数不能是立即数等。
- 跳转条件码、`SetCC` 目的必须字节寄存器等细节。
- `layout_frame_program`：把 `AllocateStack` 改成真实帧大小，保证 16 对齐。

### 8.3 Peephole（窥孔优化）

**文件**：`lib/backend/peephole.ml`
在最终汇编上滑一个“小窗口”，做局部化简：
- **比较-物化-分支融合**：`cmp; mov $0; setcc; test/cmp $0; jmpcc` 五条合成 `cmp; jmpcc` 两条
  （条件临时变量已死时）。
- **地址转发**：`lea` 出来的栈/数据地址、寄存器指针，折进随后使用它的 load/store，
  省掉地址计算和 scratch 往返。
- 跳到下一行的跳转删除；`cmp $0, r` 变 `test r, r`。

### 8.4 Emit（输出文本）

**文件**：`lib/emit.ml`
把汇编 IR 打印成 AT&T 语法 `.s`：寄存器名按宽度选（`%al/%ax/%eax/%rax`），
平台差异（Linux vs OS_X 的符号前缀/对齐伪指令/段声明）、静态数据初始化（`.quad/.long/.byte`、
地址重定位）、函数 prologue/epilogue（push rbp、保存被调用者寄存器、分配栈帧）、
`.note.GNU-stack` 段等。

> **学习提示**：fixup 这一章全是“x86 的脾气”。读它等于读一份“x86 指令限制清单”，
> 对理解真实机器非常有帮助。

---

## 9. 状态管理：显式 Context，没有全局变量

**文件**：`lib/context.ml`、`settings.ml`、`unique_ids.ml`、`types.ml`、`symbols.ml`

一次编译需要一堆**可变状态**：类型布局表、符号表、唯一名计数器、编译选项。
occc 把它们全部收进一个**显式的 `Context.t` 值**：

```ocaml
type t = {
  types : Types.tables;      (* 结构体/枚举布局、tag 名 *)
  symbols : Symbols.tables;  (* 符号表 + 取址表 *)
  ids : Unique_ids.t;        (* 唯一名计数器 *)
  settings : Settings.t;     (* platform/debug/opt_level/regalloc *)
}
```

- 每个翻译单元 `Context.create ()` 新建一份，**沿流水线显式传递**给每个 pass。
- 没有任何全局编译状态 → 编译彼此隔离，**可以在同一进程并发跑多个编译**，各用不同选项。
- 表类型定义在各自模块（`Types.tables`/`Symbols.tables`），`Context` 在其上组合，避免模块循环依赖。
- 选项 `Settings.t` 是记录而非全局 ref；`main` 每次调用构建一份传进去。

这是一个值得学习的工程决策：**把“隐藏的全局状态”变成“显式传递的值”**，
代码更可测、可重入、可推理。测试里创建两个 Context 互不干扰，正是这一设计的直接体现。

---

## 10. 诊断与命令行

**文件**：`bin/main.ml`、`lib/driver.ml`、`lib/settings.ml`

- **CLI**（cmdliner）：`--lex/--parse/--validate/--tacky/--codegen/-S/-c` 控制停在哪个阶段；
  `-O LEVEL`（校验只允许 0/1）、`--no-regalloc`、`-d`（调试 dump）、`-t`（目标平台，默认惰性 `uname` 探测，
  `--help` 不会真的去跑 uname）、`-o`、多文件。
- **驱动** `driver.ml`：私有临时目录放中间文件（`.i/.s/.o`），**不污染用户目录**；
  调 `gcc -E` 预处理、调 gcc 汇编/链接；`$CC` 可换编译器。
  多文件编译时，**没有位置的错误**（内部错误、扩展名错、命令失败）会前缀出错文件名；
  已带位置的词法/语法/语义错误原样透传，不重复前缀。
- **诊断**：词法/语法/语义错误都报 `文件:行:列`。语义错误通过 `Ast.error loc msg`
  把位置前缀进消息（仍是 `Failure`，所以驱动和测试的处理方式不变）。

---

## 11. 测试：怎么保证没写错

**文件**：`test/test_occc.ml`（`dune runtest`）

两类测试，互补：

- **差分测试（differential）**：把一批 C 程序分别用 occc 的**四种模式**
  （`-O0/-O1` × 寄存器/全栈）和 **gcc `-O0`** 编译运行，比较 **stdout + 退出码**。
  gcc 当“参考答案”，能抓住几乎所有语义/后端错误。语料覆盖算术、位运算、控制流、指针、
  数组、结构体、枚举、typedef、函数指针、逗号声明/运算符、long long、转换折叠、内联、SRA、
  magic 除法、栈对齐等。
- **单元测试**：直接对各个 pass 断言**精确输出**，钉住优化契约：
  常量折叠、代数化简、拷贝传播（含“冲突汇合不传播”的守卫）、跳转线程、死 store、
  转换折叠、switch case 归一化、词法类型、常量求值、语义/类型错误、Context 隔离等。

差分测试保证“整体行为对”，单元测试保证“每个优化按预期工作、不退化”。
新增功能/优化时，两者都加，是本项目的好习惯。

---

## 12. 学习路径与动手实验

建议按流水线顺序读，每读一节就做点小实验：

1. **词法**（`lexer.ml`）：加一个关键字/运算符；用 `--lex` 看 token 流。
2. **语法**（`parser.ml`）：纸上模拟优先级攀爬；用 `--parse -d` 看 AST。
3. **语义**（`resolve/typecheck`）：盯住 `Cast` 插入点；故意写类型错误看定位。
4. **IR**（`tacky_gen.ml`）：用 `--tacky -d` 对照源码看三地址码。
5. **优化**（`tacky_opt.ml`）：先读 `fold_constants`/`simplify_algebra`（最简单），
   再读传播/CSE/活跃性（数据流框架）；对比 `-O0`/`-O1` 的 TACKY 差异。
6. **后端**（`codegen/regalloc/fixup/peephole/emit`）：用 `-S -d` 看 `.s` 和干涉图 DOT；
   用 `--no-regalloc` 对比全栈版本。
7. **测试**：给你加的每个功能写一个差分程序 + 一个单元测试。

常用命令：

```bash
dune build                 # 构建
dune runtest               # 跑全部测试
dune exec bin/main.exe -- --tacky -d foo.c   # 看 TACKY
dune exec bin/main.exe -- -S -d foo.c        # 看汇编 + 调试 dump
dune exec bin/main.exe -- -O1 foo.c -o foo   # 优化编译
```

调试 dump（`-d`）会产出：AST 打印、`foo.debug.tacky`、分配前/后 `.s`、干涉图 `.dot`。
这些是理解每一阶段“输入→输出”的最佳材料。

---

## 附录 A：关键数据结构速查

| 结构 | 文件 | 说明 |
|---|---|---|
| `Tokens.located` | tokens.ml | `{token; pos}`，带位置的单词 |
| `Ast.exp/statement/declaration` | ast.ml | 均带 `loc` 的 AST 节点 |
| `Types.t` | types.ml | 类型；`tables` 存结构体布局/tag |
| `Symbols.entry` | symbols.ml | `{t; attrs}`，attrs 区分局部/静态/函数 |
| `Tacky.instruction` | tacky.ml | 三地址指令 |
| `Assembly.instruction/operand` | assembly.ml | 汇编 IR；`Pseudo` 待分配 |
| `Context.t` | context.ml | types+symbols+ids+settings |
| `Settings.t` | settings.ml | platform/debug/opt_level/regalloc |

类型宽度（x86-64 目标）：char=1, short=2, int=4, long=8, long long=8, 指针=8。
可分配寄存器 12 个；R10/R11 scratch；BX/R12–R15 被调用者保存。

## 附录 B：支持与不支持的 C 特性

**支持**：整型家族（含 long long/定宽名）、指针/数组/结构体/typedef/enum/函数指针、
存储类 static/extern、逗号声明与逗号运算符、goto/switch、自增自减、sizeof、
字符串字面量、隐式/显式转换、System V 结构体 ABI。

**不支持**（学习子集的边界）：浮点、动态内存、`union`、变长数组、匿名 struct/union、
柔性数组成员、`_Generic`、预处理（交给 gcc）等。

**优化**（`-O1`）：常量折叠、代数化简/强度削减、冗余转换消除、跨块拷贝/常量传播、
CSE/冗余加载消除/store-to-load 转发、函数内联、聚合标量化、循环旋转、跳转线程、
不可达消除、死 store 消除；后端 magic 除法、lea 寻址、窥孔优化、图着色寄存器分配。

---

*这份文档随代码演进；若发现与源码不符，以源码为准，并欢迎更新本文。祝学习愉快！*
