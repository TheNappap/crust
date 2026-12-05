# Lexical structure

[← Grammar overview](README.md)

The lexer ([src/lexer](../src/lexer)) turns source text into a stream of tokens. Comments are
removed first, whitespace other than newlines is skipped, and matching brackets are grouped into a
single token.

## Comments

```ebnf
line_comment  = "//" , { any character except newline } ;
block_comment = "/*" , { any character | block_comment } , "*/" ;
```

Block comments **nest**: `/* outer /* inner */ still a comment */`.

## Whitespace and newlines

Spaces and tabs only separate tokens. A newline produces a `NEWLINE` token, which the
[block layer](blocks.md) uses to end one-line bodies and to decide whether blocks are chained.
Newlines at the start and end of a bracket group are dropped.

## Identifiers and tags

```ebnf
word  = ( letter | digit | "_" ) , { letter | digit | "_" } ;
IDENT = word ;           (* not made only of digits and underscores *)
TAG   = word , "!" ;     (* no whitespace before "!" *)
UNDERSCORE = "_" ;
```

- An `IDENT` is a word that contains at least one letter, for example `x`, `my_var` or `Data`.
- A `TAG` is a word followed directly by `!`, for example `true!` or `call!`. It always names a
  [block](blocks.md#tags), even in positions where a plain identifier would be read as a variable.
- A single `_` is the `UNDERSCORE` token (used for wildcard patterns).

Crust has no reserved words. Keywords like `let` or `if` are only special at the start of a block,
so `let false = false!;` declares a variable called `false`.

## Literals

```ebnf
INT    = digit , { digit | "_" } ;
FLOAT  = INT , "." , { digit | "_" } ;   (* not followed by a second "." *)
STRING = '"' , { any character except '"' } , '"' ;
```

| Literal | Examples | Notes |
| --- | --- | --- |
| Integer | `0`, `42`, `1_000` | 64-bit signed. Underscores are ignored. |
| Float | `3.14`, `2.`, `1_0.5` | 64-bit. Digits after the `.` are optional. `1..5` is a range, not a float. |
| String | `"hello"` | No escape sequences. A string can span several lines. |

Booleans are not literals but [tags](syntax.md#literals-and-names): `true!` and `false!`.
Negative numbers are written with the prefix `-` operator.

## Symbols

| Token | Text | Token | Text |
| --- | --- | --- | --- |
| `DOT` | `.` | `RANGE` | `..` |
| `COLON` | `:` | `COLONCOLON` | `::` |
| `COMMA` | `,` | `SEMICOLON` | `;` |
| `EQ` | `=` | `EQEQ` | `==` |
| `NOT` | `!` | `NEQ` | `!=` |
| `LESS` | `<` | `LESSEQ` | `<=` |
| `GREAT` | `>` | `GREATEQ` | `>=` |
| `PLUS` | `+` | `STAR` | `*` |
| `DASH` | `-` | `SLASH` | `/` |
| `ARROW` | `->` | `ARROW2` | `=>` |

The operator tokens are `.`, `..`, `::`, `!`, `+`, `-`, `*`, `/`, `==`, `!=`, `<`, `<=`, `>` and
`>=`. See [operator precedence](syntax.md#operator-precedence).

## Groups

```ebnf
GROUP = "(" , { token } , ")"
      | "[" , { token } , "]"
      | "{" , { token } , "}" ;
```

The lexer matches brackets and turns everything between them into a single `GROUP` token that
contains the inner tokens. Unbalanced or mismatched brackets are a lexer error.
