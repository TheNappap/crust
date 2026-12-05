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
    x: Int,
    y: Int,
}

impl Point {
    fn sum(self) -> Int {
        self.x + self.y
    }
}

fn main() {
    let p = new Point{x: 3, y: 4}
    println "sum: %i", p.sum();

    let total = iter 1..6
                map x: x * x
                filter x: x > 4
                fold 0, acc, x {
                    acc + x
                }
    println "total: %i", total;
}
```

## Features

- Primitive types `Int`, `Float`, `Bool` and `String`, plus fixed-size arrays `[T; N]`
- Functions with implicit returns, nested functions and one-line bodies (`fn f(): …;`)
- `struct`s, `enum`s, `impl` blocks, methods and `trait`s with default methods
- `if`/`else`, `while` and `match`/`case` pattern matching on enums
- Iterators over ranges and arrays with chained `map`, `filter`, `for` and `fold`
- Block expressions (`{ … }`) that evaluate to their last statement
- Formatted output with `print` and `println`, using printf-style format strings
- Type inference for local variables

## Getting started

### Prerequisites

- [Rust](https://www.rust-lang.org/tools/install) 1.88 or newer (the crate uses edition 2024)
- **Windows** with the MSVC linker (`link.exe`, included in the Visual Studio Build Tools) and the
  Windows 10/11 SDK. The generated code calls the Universal C Runtime (`ucrt.lib`) for output.

### Build the compiler

```powershell
cargo build
```

### Compile and run a Crust program

The compiler takes a single source file and writes `main.o` to the current directory:

```powershell
cargo run -- test.cr
```

Then link the object file into an executable. Run this in a *Developer PowerShell / Command Prompt
for Visual Studio* so `link` is on your `PATH`, and adjust the SDK version to the one you have
installed:

```powershell
link /OUT:main.exe /ENTRY:main /LibPath:"C:\Program Files (x86)\Windows Kits\10\Lib\10.0.26100.0\um\x64" main.o "C:\Program Files (x86)\Windows Kits\10\Lib\10.0.26100.0\ucrt\x64\ucrt.lib"
.\main.exe
```

[build_and_link.cmd](build_and_link.cmd) and [link_cmd.txt](link_cmd.txt) contain the same commands.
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
