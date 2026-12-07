# Syntax

[← Grammar overview](README.md)

This page lists every block tag and what it accepts. See [blocks.md](blocks.md) for how headers,
bodies and chains are split, and [lexical.md](lexical.md) for the tokens.

In the rules below, `body` means either a braced body or a one-line body:

```ebnf
body       = "{" , statements , "}"
           | ":" , statement ;
statements = { statement , ";" } , [ statement ] ;   (* see "Values of bodies" in blocks.md *)
```

## Program

```ebnf
program = { item } ;
item    = function | struct | enum | trait | impl ;
```

A program needs a `fn main()`.

## Types

```ebnf
type = "int" | "float" | "bool" | "string"
     | "[" , type , ";" , INT , "]"        (* fixed-size array *)
     | IDENT ;                             (* struct or enum name *)
```

| Type | Description |
| --- | --- |
| `int` | 64-bit signed integer |
| `float` | 64-bit floating point number |
| `bool` | `true!` or `false!` |
| `string` | String literal |
| `[T; N]` | Array of `N` values of type `T`, for example `[int; 2]` |
| `Name` | A user-defined `struct` or `enum` |

Local variables are inferred and can't be annotated.

## Items

### Functions

```ebnf
function   = "fn" , IDENT , "(" , [ params ] , ")" , [ "->" , type ] , [ body ] ;
params     = param , { "," , param } ;
param      = IDENT , ":" , type
           | "self" ;                      (* only as the first parameter, in impl/trait *)
```

```rust
fn add(a: int, b: int) -> int {
    a + b
}

fn greet(): println "hello";
```

- Without `->`, the function returns nothing.
- The last statement without a `;` is the return value. `return` exits early.
- Functions can be declared inside blocks. They are visible throughout their containing block and
  its child scopes, and can shadow functions from outer scopes.
- A function without a body is a *signature*, which is only allowed inside a `trait`.

### Structs

```ebnf
struct = "struct" , IDENT , "{" , [ field , { "," , field } , [ "," ] ] , "}" ;
field  = IDENT , ":" , type ;
```

```rust
struct Data {
    a: int,
    arr: [int; 2],
}
```

### Enums

```ebnf
enum = "enum" , IDENT , "{" , [ IDENT , { "," , IDENT } , [ "," ] ] , "}" ;
```

```rust
enum Option {
    None,
    Some,
}
```

Variants don't carry data.

### Impl blocks

```ebnf
impl = "impl" , IDENT , "{" , { function } , "}"
     | "impl" , IDENT , "for" , IDENT , "{" , { function } , "}" ;   (* trait for type *)
```

Functions whose first parameter is `self` are methods. Other functions are associated functions,
called with `.Type::name()`.

### Traits

```ebnf
trait = "trait" , IDENT , "{" , { function } , "}" ;
```

A trait contains signatures (functions without a body, ending in `;`) and default methods.
An `impl Trait for Type` block has to implement every signature and can't add other functions.

```rust
trait Num {
    fn num() -> int;
    fn double_num(self) -> int {
        return self.num() * self.num();
    }
}

impl Num for Data {
    fn num(self) -> int {
        return self.a + self.b;
    }
}
```

## Statements

```ebnf
statement = let | mut | print | return | call
          | function | if | while | match | iter
          | expression ;
```

### Variables

```ebnf
let             = "let" , IDENT , "=" , expression ;
mut             = "mut" , assignable_item , "=" , expression ;
assignable_item = ( IDENT | "." , IDENT , { "[" , expression , "]" } )
                , { "." , IDENT , { "[" , expression , "]" } } ;
```

`let` declares a variable. `mut` assigns a new value to an existing variable, one of its fields or
an array element. The new value must have the same type:

```rust
let count = 0;
mut count = count + 1;
mut data.b = 333;
mut .arr[1] = 12;
mut .grid[i][0] = 5;
mut .data.arr[1] = 4;
```

### Printing

```ebnf
print   = "print"   , [ expression , { "," , expression } ] ;
println = "println" , [ expression , { "," , expression } ] ;
```

The first expression is a Rust-style format string, which can be computed at runtime. The
remaining expressions are its arguments. `println` adds a newline, and `println;` prints an
empty line. Values use Rust's display formatting; booleans print as `true` or `false`.

Supported placeholders are `{}` and positional indexes such as `{1}`. Escape literal braces
with `{{` and `}}`. Width, alignment (`<`, `>` or `^`) and precision are supported, for
example `{:>8.2}`. Other Rust formatting options, including named arguments, dynamic width
and debug formatting, are not supported. Invalid formats and missing arguments terminate the
program with an error.

An array argument passes all of its elements: `println "[{}, {}]", data.arr;`.

### Return

```ebnf
return = "return" , [ expression ] ;
```

### Call

```ebnf
call = ( "call" | "call!" ) , IDENT , [ "::" , IDENT ] , "(" , [ args ] , ")" ;
```

`call! f(x);` does the same as `.f(x);`.

## Control flow

### If / else

```ebnf
if   = "if" , expression , body , [ else ] ;
else = "else" , body ;
```

```rust
if x < 10 {
    println "small";
} else {
    println "big";
}

if ready: println "go"
else: println "wait";
```

`if`/`else` is an expression: the value of the chosen body is the value of the `if`. There is no
`else if`, so nest an `if` inside the `else` body instead.

### While

```ebnf
while = "while" , expression , body ;
```

### Match

```ebnf
match   = "match" , expression , "{" , { case } , "}" ;
case    = "case" , pattern , body ;
pattern = "_"                              (* matches anything *)
        | IDENT
        | IDENT , "::" , IDENT ;           (* enum variant *)
```

```rust
match opt {
    case Option::Some: println "some";
    case Option::None: println "none";
    case _: println "default";
}
```

### Iterators

```ebnf
iter      = "iter" , expression , { [ "=>" ] , transform } , [ [ "=>" ] , consumer ] ;
transform = "map"    , IDENT , body
          | "filter" , IDENT , body ;
consumer  = "for"    , IDENT , body
          | "fold"   , expression , "," , IDENT , "," , IDENT , body ;
```

The source is a range (`start..end`, where both are integer literals and `end` is exclusive) or
an array. Chain transforms with `=>` or by starting the next one on a new line.

- `map x: …` replaces each element with the value of the body.
- `filter x: …` keeps elements for which the body is `true!`.
- `for x { … }` runs the body for every element.
- `fold init, acc, x { … }` starts with `acc = init`, sets `acc` to the value of the body for
  every element `x` and returns the final `acc`.

```rust
iter 0..3 => for i {
    println "{}", i;
}

let sum = iter 3..7
            map x: x + 2
            filter x: x < 9
            fold 0, acc, x {
                acc + x
            }
```

## Expressions

```ebnf
expression = primary
           | prefix_op , expression
           | expression , binary_op , expression ;

prefix_op  = "-" | "!" | "." ;
binary_op  = "*" | "/" | "+" | "-"
           | "==" | "!=" | "<" | "<=" | ">" | ">="
           | ".." | "." | "::" ;

primary    = INT | FLOAT | STRING | IDENT | "_"
           | "true!" | "false!"
           | "(" , expression , ")"
           | "[" , [ args ] , "]"              (* array literal *)
           | "{" , statements , "}"            (* block expression *)
           | construct
           | if | match | iter ;

args       = expression , { "," , expression } ;
```

### Literals and names

- Numbers and strings are literals, see [lexical.md](lexical.md#literals).
- `true!` and `false!` are the booleans. Without `!`, `true` and `false` are ordinary names.
- An identifier on its own refers to a variable or parameter.

### The dot operator

The `.` operator is used for function calls, method calls, field access, array indexing and
constructing values.
It comes in two forms:

- **Prefix** `.name`: refers to a function, variable or type in the current scope.
- **Binary** `value.name`: refers to a method or field of `value`.

The right operand of `.` can be followed by an argument list `(…)`, which makes it a call, and
by any number of indexes `[…]`, which are applied to the result.

| Syntax | Meaning |
| --- | --- |
| `.f(a, b)` | Call the function `f` |
| `.Type::f(a)` | Call the associated function `f` of `Type` |
| `.Data{a: 1}` | Construct a struct, see [constructing values](#constructing-values) |
| `.Enum::Variant` | Construct an enum value |
| `.x` | The variable `x` (the same as plain `x`) |
| `.arr[i]`, `.arr[i][j]` | Index the array variable `arr` |
| `value.m(a)` | Call method `m` with `value` as `self` |
| `value.field` | Read a field |
| `value.field[i]` | Index an array field |
| `.f()[i]` | Index the array returned by a call |

#### Why the leading `.`?

A word followed by something other than an operator starts a [tagged block](blocks.md#tags). So
`f(x)` would be read as a block with the tag `f` and fail with *Definition for block not found*.
The `.` turns it into an operator expression, which is why calls and indexing always need a dot,
even on local names. `call! f(x)` is an alternative way to write `.f(x)`.

#### Chaining

Dot expressions can be chained. Each `.` works on the result of the expression to its left:

```rust
.Data::new().a()          // call Data::new, then the method a on the result
.Data::new().arr[0]       // call Data::new, read the field arr, index it
data.double_num() * 2     // `.` binds tighter than arithmetic
```

The `(…)` arguments and `[…]` indexes belong to the `.` right before them. Since `::` binds tighter
than `.` (see [precedence](#operator-precedence)), `.Type::f()` calls the path `Type::f`.

Indexes must be an `int` within the array. A literal index outside the array is a type error, and
any other index outside the array stops the program at runtime.

#### Limitations

- Indexing always needs a `.` before the indexed name: write `.arr[0]`, not `arr[0]`.

### Constructing values

```ebnf
construct = ( "." | "new" ) , IDENT , "{" , [ field , { "," , field } ] , "}"
          | ( "." | "new" ) , IDENT , "::" , IDENT ;
field     = IDENT , ":" , expression ;
```

```rust
let d = .Data{a: 1, b: 2, arr: [3, 4]};
let o = .Option::Some;
```

The `.` form is preferred; `new Data{…}` and `new Option::Some` do the same. Struct fields must be
listed in the order they are declared. The field names aren't checked.

### Operators

| Operator | Operands | Meaning |
| --- | --- | --- |
| `-x` | `int`, `float` | Negation |
| `!x` | `bool` | Logical not |
| `+` | `int`, `float`, `string` | Addition, or concatenation for strings |
| `-` `*` `/` | `int`, `float` | Arithmetic |
| `==` `!=` | `int`, `float`, `bool`, `string`, enums, arrays of these | Equality, by content for strings and element by element for arrays |
| `<` `<=` `>` `>=` | `int`, `float`, `bool`, `string`, enums | Comparison, alphabetical for strings and `false < true` for bools |
| `a..b` | Integer literals | Range from `a` up to, but not including, `b` |
| `a::b` | Names | Path, as in `Type::function` or `Enum::Variant` |

### Operator precedence

From tightest to loosest binding:

| Level | Operators | Position |
| --- | --- | --- |
| 1 | `::` | Binary |
| 2 | `.` | Prefix |
| 3 | `.` | Binary |
| 4 | `!` `-` | Prefix |
| 5 | `*` `/` | Binary |
| 6 | `+` `-` | Binary |
| 7 | `==` `!=` `<` `<=` `>` `>=` | Binary |
| 8 | `..` | Binary |

Parentheses override precedence: `(a + b) * c`.

Binary operators on the same level group from left to right, so `10 - 4 - 3` is
`(10 - 4) - 3` = `3`.
