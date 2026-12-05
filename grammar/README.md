# Crust grammar

This folder describes the syntax of Crust. The grammar is split into three parts, from low level to
high level:

1. [Lexical structure](lexical.md): characters become tokens (identifiers, literals, symbols,
   bracket groups).
2. [Blocks](blocks.md): tokens are split into *blocks*, each with a tag, a header, a body and an
   optional chained block. This layer is what makes Crust different from most languages.
3. [Syntax](syntax.md): what each block tag accepts, plus expressions and operator precedence.

## Notation

Grammar rules use [EBNF](https://en.wikipedia.org/wiki/Extended_Backus%E2%80%93Naur_form):

| Notation | Meaning |
| --- | --- |
| `rule = … ;` | Definition |
| `"text"` | Literal token |
| `a , b` | `a` followed by `b` (the comma is often omitted for readability) |
| `a \| b` | Either `a` or `b` |
| `[ a ]` | Optional `a` |
| `{ a }` | Zero or more `a` |
| `( a )` | Grouping |
| `(* … *)` | Comment |
| UPPERCASE | Token from the [lexer](lexical.md) |

## Quick reference

```rust
// Items (only these are allowed at the top level)
struct Name { field: Type, … }
enum Name { Variant, … }
trait Name { fn sig(self) -> Type; fn default(self) -> Type { … } }
impl Name { fn … }
impl Trait for Name { fn … }
fn name(param: Type, …) -> Type { … }
fn name(): statement;

// Statements
let name = expression;
mut name = expression;            // reassign
mut name.field = expression;      // reassign a field
mut .name[index] = expression;    // reassign an array element
print "format %i", args…;
println "format %s", args…;
return expression;
call! name(args…);

// Control flow
if cond { … } else { … }
if cond: statement else: statement;
while cond { … }
match value { case Enum::Variant: statement; case _: statement; }
iter 0..10 => map x: x * 2 => filter x: x > 4 => for x { … }
iter array => fold 0, acc, x { acc + x }

// Expressions
.function(args)                   // call a function (the `.` is required)
.Type::function(args)             // call an associated function
value.method(args)                // call a method
value.field                       // access a field
.array[i][j]                      // index an array
.Struct{field: value, …}          // construct a struct (or `new Struct{…}`)
.Enum::Variant                    // construct an enum value (or `new Enum::Variant`)
[1, 2, 3]                         // array literal
{ let a = 1; a + 1 }              // block expression
true!  false!                     // booleans
```
