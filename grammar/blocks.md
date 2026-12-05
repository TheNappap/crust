# Blocks

[← Grammar overview](README.md)

Crust doesn't parse with a fixed statement grammar. The parser ([src/parser](../src/parser)) first
splits the token stream into **blocks**. Every block is then handed to the *block definition* that
matches its tag ([src/block_definitions](../src/block_definitions)), which decides how the header
and body are interpreted. The per-tag rules are listed in [syntax.md](syntax.md).

## Anatomy of a block

```ebnf
block     = tag , header , [ body ] , [ chain ] ;
tag       = IDENT | operator ;
header    = { token } ;
body      = ":" , { token }                 (* one-line body *)
          | "=" , { token }                 (* value body: the rest of the statement *)
          | GROUP_BRACES ;                  (* "{ … }" *)
chain     = [ "=>" ] , block ;
```

```text
 tag    header           body
 ───   ──────────   ─────────────────────
 fn    plus(a: int)  { a + 1 }

 let   x             = 5 * 2;

 if    a < b         : println "less"        ← one-line body ends at a newline…
 else                : println "not less";   ← …so the next line is chained to it
```

### Tags

The first token of a block decides what kind of block it is:

| First token | Block |
| --- | --- |
| `IDENT` followed by another token (not an operator) | Tagged block, for example `let x = 1` or `if x { … }` |
| `IDENT` with `!` (a forced tag) | Tagged block, even when nothing or an operator follows, for example `true!` or `call! f()` |
| Operator | Operator block (`-x`, `.f()`, `a + b`, see [expressions](syntax.md#expressions)) |
| Literal, `IDENT` on its own, `_`, or a bracket group | Anonymous block, which is a plain expression |

This is why a word like `true` on its own is a variable name, while `true!` is the boolean block.

Inside an expression, an `IDENT` followed by an operator is normally a variable, as in `x - 1`. The
exception are the tags of blocks whose header can start with an operator: `return`, `if`, `while`,
`match`, `iter`, `mut`, `print` and `println`. In `return -1`, `return` is the tag and `-1` is the
header, so it starts a `return` block instead of subtracting 1 from a variable `return`.

### Header

The header is every token after the tag up to the first `:`, `=`, `;`, `=>`, newline or `{ … }`
group. Inside an expression, and in a block that starts with an operator, operators also end the
header. The exception is `::` right after a tagged block inside an expression, so `new Option::Some`
in `x == new Option::Some` stays one header.

### Body

What follows the header determines the body:

- **`{ … }`**: the contents of the braces.
- **`:`**: a one-line body. It runs until the next `;`, `=>` or newline. If the body ends in a
  `{ … }` group, that group is part of the body, as in `for i: if i == 1 { … }`.
- **`=`**: everything up to the end of the statement. Used by `let` and `mut`.
- Nothing: the block has no body (`return x;`, `println "hi";`, `fn sig(self) -> int;`).

An operator block can only have a `{ … }` body. It's the field list of a struct, as in `.Data{a: 1}`,
and is handled like the `(…)` and `[…]` groups after a name.

### Chains

When a block ends with a newline, `=>` or a `{ … }` group and more tokens follow in the same
statement, those tokens form a **chained block**. The chained block receives the result of the
previous block as its input:

```rust
if cond { … } else { … }           // `else` takes the `if` as input

iter 0..10 => map x: x + 1         // `map` takes the iterator as input
            filter x: x < 5        // newline ends the `map` body, `filter` is chained
            for x { println "%i", x; }
```

Blocks that need an input (`else`, `map`, `filter`, `for`, `fold`) can only appear in a chain.
A blank line breaks a chain, and so does a `;` right after a `{ … }` group: `if c { … };` can't be
followed by `else`.

## Statements

A body (or the whole file) is a sequence of statements. A statement collects tokens up to:

- the first `;`, or
- the first `{ … }` group that is followed by a newline or the end of input.

A `;` right after a `{ … }` group is optional and ends the statement there.

So `if … { … } else { … }` is one statement because `else` is on the same line as the closing
`}`, and a statement can span several lines until one of those two terminators. A newline alone
does **not** end a statement:

```rust
let x = 5;          // ✔
let y = x + 1       // ✘ the next line would be chained into this block
println "%i", y;
```

### Values of bodies

The last statement of a body is the value of that body when it does not end with `;`. This is how
functions return implicitly and how block expressions produce a value:

```rust
fn double(x: int) -> int {
    x * 2                   // returned
}

let y = {
    let a = 8;
    a + 5                   // the value of the block
}
```

## Top level

A source file is a sequence of blocks. Only items are allowed at the top level: `fn`, `struct`,
`enum`, `trait` and `impl`. Execution starts at `fn main()`.
