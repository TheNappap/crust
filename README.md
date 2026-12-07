# Crust

> [!WARNING]
> Crust is a **toy language**, built for fun and learning. It is incomplete, has known bugs and
> rough edges, and its syntax may change at any time. Don't use it for anything serious.

Crust is a small, statically typed, compiled programming language written in Rust.
Its syntax is inspired by Rust, but its parser works differently: Crust code is built from
**blocks**. A *tag* (a keyword like `fn`, `if` or `iter`) is followed by a *header* and a *body*,
and a block can be *chained* into the next one, as in `if … else …` or `iter … map … filter … fold …`.

Source files are type checked and compiled to native machine code with
[Cranelift](https://cranelift.dev/), producing an object file that is linked into an executable.

```rust
struct Point {
    x: int,
    y: int,
}

impl Point {
    fn sum(self) -> int {
        self.x + self.y
    }
}

fn main() {
    let p = .Point{x: 3, y: 4}
    println "sum: {}", p.sum();

    let total = iter 1..6
                map x: x * x
                filter x: x > 4
                fold 0, acc, x {
                    acc + x
                }
    println "total: {}", total;
}
```

## Features

- Primitive types `int`, `float`, `bool` and `string`, plus fixed-size arrays `[T; N]`
- Functions with implicit returns, nested functions and one-line bodies (`fn f(): …;`)
- `struct`s, `enum`s, `impl` blocks, methods and `trait`s with default methods
- `if`/`else`, `while` and `match`/`case` pattern matching on enums
- Iterators over ranges and arrays with chained `map`, `filter`, `for` and `fold`
- Block expressions (`{ … }`) that evaluate to their last statement
- Formatted output with `print` and `println`, using a subset of Rust-style format strings
- Type inference for local variables

## Getting started

### Prerequisites

- [Rust](https://www.rust-lang.org/tools/install) 1.88 or newer (the crate uses edition 2024)
- A native linker and C runtime for the host platform. On Windows, install the Visual Studio
  C++ Build Tools and Windows SDK.

### Build the compiler

```powershell
cargo build
```

### Compile and run a Crust program

The compiler takes a single source file and writes `main.o` and a Rust printing library
(`main_print.lib` on MSVC, `libmain_print.a` elsewhere) to the current directory.
The `rustc` command must be available on `PATH` when compiling:

```powershell
cargo run -- test.cr
```

On x64 Windows, `.\build_and_link.cmd` compiles the example and links both outputs; it
initializes the Visual Studio build environment if necessary. Alternatively, link manually
from an x64 *Developer PowerShell / Command Prompt for Visual Studio*:

```powershell
link /OUT:main.exe main.o main_print.lib kernel32.lib ntdll.lib userenv.lib ws2_32.lib dbghelp.lib /defaultlib:msvcrt
.\main.exe
```

On Unix-like systems, use the platform's C compiler and native libraries, for example on Linux:

```sh
cc main.o libmain_print.a -o main -ldl -lpthread -lm
./main
```

The native libraries needed by Rust can vary by target and toolchain; pass
`--print native-static-libs` to `rustc` when compiling a static library to inspect them.
[build_and_link.cmd](build_and_link.cmd) and [link_cmd.txt](link_cmd.txt) contain the Windows commands.
[test.cr](test.cr) is an example program that covers most of the language.

### Run the tests

```powershell
cargo test
```

## Language reference

The full syntax is documented in the [grammar](grammar/) folder:

- [Overview](grammar/README.md)
- [Lexical structure](grammar/lexical.md): tokens, literals, comments
- [Blocks](grammar/blocks.md): how source code is split into blocks, headers, bodies and chains
- [Syntax](grammar/syntax.md): items, statements, expressions and operator precedence

## Project structure

| Path | Description |
| --- | --- |
| [src/lexer](src/lexer) | Turns source text into tokens. Comments are stripped and brackets are grouped. |
| [src/parser](src/parser) | Splits tokens into blocks and builds the syntax tree. |
| [src/block_definitions](src/block_definitions) | One definition per block tag (`fn`, `if`, `iter`, operators, …) that parses it into an expression. |
| [src/type_check.rs](src/type_check.rs) | Type inference and type checking. |
| [src/codegen](src/codegen) | Generates native code with Cranelift. |
| [src/std_lib.rs](src/std_lib.rs) | Built-in types and imported C runtime functions. |

Adding a language construct usually means adding a `BlockDefinition` in
[src/block_definitions](src/block_definitions) and registering it in
[block_definitions.rs](src/block_definitions.rs).
