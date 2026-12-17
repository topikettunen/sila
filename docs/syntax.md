# Syntax

> **Note**: syntax written in here is mainly for designing what the syntax I
> would like to have. This means that it isn't necessarily implemented in code
> as so yet. Also, this syntax might change at least in the early phases of
> development at will.

Sila is a statically typed array language with an ASCII syntax. Programs are
built from whole-array operations: primitives, adverbs and trains in the
APL/K tradition. Array shapes are part of the type, so shape errors are caught
at compile time and the compiler knows enough to emit tight, allocation-free
code.

## Influences

| Source | What Sila borrows |
|---|---|
| **APL** | Right-to-left evaluation without precedence, monadic/dyadic valence, stranding, trains, the rank operator |
| **K** | The ASCII primitive set, adverbs (`/ \ ' /: \: ':`), seeded fold, `m[i; j]` indexing, `(a; b)` lists, `` `symbols ``, negative-literal rule |
| **q** | Explicit argument lists (`{[a; b] ...}`), word-named built-ins for less common primitives (`Floor`, `Drop`, ...) |
| **J** | `NB.` comments; the idea of an ASCII-only array language |
| **BQN** | Role by spelling (`value`, `Function`, `_adverb`, `_conjunction_`), `?` guards, `;` clauses, immediate blocks, combinators such as `_under_`, leading-axis semantics |
| **Futhark** | Sizes in types (`[n]Float`), existential sizes, size-dependent functions, uniqueness types (`*`), in-place updates, `loop`, regular arrays |
| **Remora** | Typed rank polymorphism: functions are typed on cells and lifted over frames with prefix agreement; boxes for ragged data |
| **Clean** | A unique `*World` value for pure I/O |
| **Original Sila** | `name : Type := value` definitions, `<>` for not-equal |

Each section below names its sources too.

## Comments

*From J.*

`NB.` starts a comment that runs to the end of the line. There are no block
comments.

```
NB. a full-line comment
x := 1 2 3   NB. a trailing comment
```

`NB` is reserved and cannot be used as a name.

## Names and roles

*From BQN.*

How a name is spelled tells the parser its **role**, so `a F b G c` can be
parsed without knowing any types:

| Spelling | Role | Examples |
|---|---|---|
| `lowercase` | value | `xs`, `prices`, `n` |
| `Capitalized` | function | `Avg`, `Dot`, `Circle` |
| `_name` | 1-modifier (adverb) | `_swap`, `_twice` |
| `_name_` | 2-modifier (conjunction) | `_under_`, `_atop_` |

Type names are Capitalized too. Used as functions, they convert: `Float 3`,
`U32 b`.

Reserved name: `NB`.

Keywords: `type`, `extern`, `loop`, `for`, `while`, `do`.

## Literals

*From K (lists, symbols, negative literals) and APL (stranding).*

```
42  -3  1.5  1e-9  0xFF        NB. numbers
"hello\n"                      NB. string: [n]Char
`aapl                          NB. symbol: Sym
1 2 3                          NB. stranding: juxtaposed values form an array, [3]Int
(1 2; 3 4)                     NB. list of rows: [2, 2]Int
```

A `-` directly followed by a digit, with whitespace, `(`, `[`, `;` or the start
of the line before it, is a negative literal, so `1 -2 3` is a three-element
array. Write subtraction as `a - 2` or `a-2`.

All elements of an array must have the same type and shape. Arrays are regular,
so `(1 2; 3 4 5)` is a type error. Use boxes for ragged data (see
[Boxes](#boxes)).

String escapes: `\n`, `\t`, `\\`, `\"`, `\xHH`.

### Literal types

A number literal has no fixed type. It takes its type from context:

```
h : U32 := 2166136261          NB. U32 from the annotation
h * 16777619                   NB. U32, because h is U32
2166136261 F/ bytes            NB. the fold's seed type, from F
```

If the context doesn't decide, integer literals default to `Int` (`I64`) and
fractional or exponent literals to `Float` (`F64`).

These are compile errors:

- a literal outside the range of its type: `300` as `U8`, `-1` as `U32`
- a fractional literal as an integer type: `1.5` as `Int`

An integer literal can be used as a float type: `2` as `F32` is fine.

## Definitions

*From original Sila; `<-` from APL's `←`.*

```
xs := 1 2 3                    NB. define, type inferred
v : [3]Int := 1 2 3            NB. define with a type
xs <- xs + 1                   NB. modify an existing binding
buf[i] <- 0                    NB. in-place update (needs a unique array)
```

A type signature can also stand on its own line before the definition:

```
Avg : [n]Float -> Float
Avg := +/ % #
```

Definitions inside a block are local to that block. Functions are pure:
`<-` only rebinds a local name or updates a unique array (see
[Uniqueness](#uniqueness-and-in-place-updates)).

### Locals

```
Stats : [n]Float -> [2]Float := {[v]
  len  := Float # v                NB. define, type inferred
  mean : Float := (+/ v) % len     NB. define with a type
  dev  := v - mean
  dev  <- Sq dev                   NB. rebind an existing local
  mean , Sqrt (+/ dev) % len
}
```

- **Closures:** a nested block can read the locals of the blocks around it,
  but cannot rebind them.

  ```
  Fnv1a : [n]U8 -> U32 := {[bytes]
    prime := 16777619
    2166136261 {[hash; byte] (hash Xor U32 byte) * prime}/ bytes
  }
  ```

- **One definition per name:** defining a name twice with `:=` in the same
  block is a compile error; use `<-` to change it. A nested block may shadow a
  name from an outer block.

- **Arguments are locals:** `v <- v - Avg v` is allowed. A unique argument
  (`*[n]a`) can be updated in place but not shared.

- **Local functions:** role follows spelling, so a Capitalized name bound to a
  block is a function. Its types are inferred from how it is used, so it needs
  no signature.

  ```
  {[v]
    Norm := {[u] u % +/ u}
    Norm Abs v
  }
  ```

## Types

### Scalars

*Fixed-width names as in Rust/Zig.*

```
Bool  Char  Sym
U8  U16  U32  U64
I8  I16  I32  I64
F32  F64
```

Aliases: `Int` = `I64`, `Float` = `F64`, `Char` = `U8` (so strings are byte
arrays). Integer arithmetic wraps on overflow.

### Arrays and sizes

*From Futhark.*

A scalar is a rank-0 array. Array types put the shape before the element type:

```
[3]Int                         NB. fixed size
[n]Float                       NB. size variable n, inferred from use
[m, n]Float                    NB. matrix
[?k]Int                        NB. existential size: only known at runtime
[n*4]U8   [n+1]U8              NB. constant arithmetic on sizes
```

Size variables are unified like type variables, so mismatched shapes are
compile errors. Functions that filter (`&`, `=` group, parsing) return
existential sizes such as `[?k]Int`.

### Shape variables

*From Remora.*

`[*s]a` is an array of any shape `s`, used for rank-polymorphic signatures.
`[*s, n]a` has any number of leading axes and a last axis of size `n`.

### Boxes

*From Remora.*

`Box t` wraps an array so it can be an element of another array. This is the
only way to have ragged data:

```
words : [?m]Box [?k]Char
```

### Function types

A dyadic function's type is written `(left, right) -> result`. A size can come
from a value argument (Futhark's size-dependent functions):

```
Avg  : [n]Float -> Float
Dot  : ([n]Float, [n]Float) -> Float
Iota : (n: Int) -> [n]Int
Take : (k: Int, [n]a) -> [k]a
```

An **ambivalent** function (usable with one or two arguments) lists both
signatures, separated by `;`:

```
Log : Float -> Float ; (Float, Float) -> Float
```

Lowercase names in types (`a`, `b`) are type variables.

### User-defined types

*Sketch: under construction.*

```
type Shape := Circle Float | Rect [2]Float
```

Constructors are Capitalized functions: `Circle 1.0`, `Rect 2.0 3.0`. Each
carries one payload (a scalar or an array). They are taken apart with
patterns in argument lists (see [Patterns](#patterns)).

## Evaluation

*From APL and K.*

Evaluation is **right to left with no precedence**. A function takes its right
argument from everything to its right. Its left argument is only the
value (or strand) directly to its left:

```
2 * 3 + 4                      NB. 14
F b                            NB. monadic
a F b                          NB. dyadic, infix
F 1 2 3                        NB. F applied to the array 1 2 3
(2 * 3) + 4                    NB. 10
```

Functions take one or two arguments. For more, pass an array.

Indexing uses brackets, with `;` between axes (K), or the `@` primitive:

```
xs[3]
m[i; j]
xs @ 0 2 4
```

## Rank polymorphism

*From Remora; leading-axis agreement from BQN and J.*

A function's type describes the **cells** it works on. Given bigger arrays, it
is automatically applied across the extra leading axes (the **frame**). The two
arguments' frames must agree by prefix, and the result's shape is the longer
frame followed by the result cell's shape. This is checked at compile time.

```
m : [r, n]Float
v : [n]Float
Dot : ([n]Float, [n]Float) -> Float

Sq 1 2 3                       NB. Sq : Float -> Float, lifted → [3]Float
m Dot v                        NB. frames [r] and [] → [r]Float (matrix-vector product)
m + v                          NB. adds v[i] to every element of row i
1 2 3 + 4 5                    NB. compile error: frames [3] and [2] don't agree
```

Because of lifting, there is no separate "each" for scalar functions.

## Primitives

*From K; one meaning per valence, as static types require.*

| Glyph | Monadic | Dyadic |
|---|---|---|
| `+` | flip (transpose) | add |
| `-` | negate | subtract |
| `*` | first | multiply |
| `%` | reciprocal | divide |
| `^` | exp | power |
| `!` | range: `!5` is `0 1 2 3 4` | mod: `2 ! x` is `x` mod 2 |
| `#` | count | take |
| `$` | shape | reshape |
| `,` | enlist | concatenate |
| `&` | where | min (and, on `Bool`) |
| `\|` | reverse | max (or, on `Bool`) |
| `<` | grade up | less than |
| `>` | grade down | greater than |
| `<=` `>=` | — | less/greater or equal |
| `=` | group | equal |
| `<>` | — | not equal |
| `~` | not | match (whole-array equality) |
| `@` | — | index |

Longer glyph sequences win (maximal munch): `<=` is one token. Write `x < -1`,
not `x<-1`, which reads as `x <- 1`.

### Named built-ins

*From q.*

Less common primitives are ordinary Capitalized functions:

```
Floor  Ceil  Sqrt  Ln  Div               NB. arithmetic (Div: integer division)
Drop  Rotate  Scatter  Hist              NB. structural
And  Or  Xor  Not  Shl  Shr  Rotl  Rotr  NB. bitwise
Bits                                     NB. reinterpret memory (see Low-level)
```

## Adverbs

*From K; the rank operator from APL (`⍤`) and J (`"`).*

An adverb follows the function it modifies, with no space:

| Adverb | Name | Example | Meaning |
|---|---|---|---|
| `/` | over | `+/ xs` | reduce |
| `/` | over, with seed | `0 F/ xs` | left fold starting from `0` |
| `\` | scan | `+\ xs` | running reduce |
| `'` | cells | `F' m` | `F` on each major cell (row) |
| `'k` | rank | `+/'1 m` | `F` on rank-`k` cells |
| `/:` | each-right | `a F/: xs` | `a F` each item of `xs` |
| `\:` | each-left | `xs F\: b` | each item of `xs` `F b` |
| `':` | each-prior | `-': xs` | `F` between neighbouring items |

`'` followed directly by digits is the rank adverb. `F' 1 2` (with a space) is
cells applied to `1 2`.

### Fold direction

*From K. APL's `/` folds from the right instead.*

`/` and `\` work **left to right**. In a seeded fold `s F/ xs`, `F` gets the
accumulator as its left argument and the next element as its right argument:

```
s F/ a b c     NB. ((s F a) F b) F c
F/ a b c       NB. (a F b) F c
F\ a b c       NB. a, (a F b), ((a F b) F c)
```

For an associative `F` (`+`, `*`, `&`, `|`, ...), the direction doesn't change
the result, and the compiler may evaluate the fold in parallel. For any other
`F`, the fold runs in order. FNV-1a (see [Examples](#examples)) relies on this.

A seeded fold over an empty array returns the seed. An unseeded fold over an
empty array returns the identity of a primitive (`0` for `+/`, `1` for `*/`).
For a function with no known identity it's a runtime error, so use a seed.

## Combinators

*From BQN.*

In the table, `a` is the left argument and `b` the right one.

| Modifier | BQN | Monadic | Dyadic |
|---|---|---|---|
| `F _swap` | `˜` | `b F b` | `b F a` |
| `F _atop_ G` | `∘` | `F G b` | `F a G b` |
| `F _over_ G` | `○` | `F G b` | `(G a) F G b` |
| `F _before_ G` | `⊸` | `(F b) G b` | `(F a) G b` |
| `F _after_ G` | `⟜` | `b F G b` | `a F G b` |
| `F _under_ G` | `⌾` | apply `F` to the part `G` selects, put it back | |
| `F _pow_ n` | `⍟` | apply `F` `n` times | |

```
Inc3 : [n]Int -> [n]Int := {[v] 1 + v} _under_ {[v] 3 # v}   NB. add 1 to the first three
```

## Trains

*From APL and BQN.*

A parenthesised sequence of functions is a train:

```
(F G H) b      NB. fork:  (F b) G (H b)
a (F G H) b    NB.        (a F b) G (a H b)
(G H) b        NB. atop:  G (H b)
a (G H) b      NB.        G (a H b)
(2 * F)        NB. a value on the left of a fork is used as is
```

```
Avg : [n]Float -> Float := +/ % #
```

A train on the right of `:=` doesn't need its own parentheses.

## Blocks

*Argument lists from q; immediate blocks, guards and `;` clauses from BQN.*

A block `{...}` that starts with an argument list `[...]` is a function. A
block without one is **immediate**: it runs where it stands and its value is
its last statement.

The argument list names the parameters, separated by `;`. One name makes a
monadic function, two make a dyadic one: the first name is the left argument,
the second the right. There are no implicit argument names.

```
Sq  : Float -> Float := {[v] v * v}
Hyp : (Float, Float) -> Float := {[a; b] Sqrt (Sq a) + Sq b}

Sq 3.0                         NB. 9.0
3.0 Hyp 4.0                    NB. 5.0
```

The types of a block's parameters come from the signature. A block passed to
an adverb or a modifier gets them from that context instead:

```
2166136261 {[hash; byte] (hash Xor U32 byte) * 16777619}/ bytes
```

A named function calls itself by its name:

```
Fact : Int -> Int := {[k]
  k <= 1 ? 1
  k * Fact k - 1
}
```

Functions take one or two arguments. For more, pass an array and take it apart
in the argument list (see [Patterns](#patterns)).

### Multiline blocks

The body starts after the argument list. Newlines separate statements, and a
block's value is its last statement:

```
Stats : [n]Float -> [2]Float := {[v]
  len  := Float # v
  mean := (+/ v) % len
  var  := (+/ Sq v - mean) % len
  mean , Sqrt var
}
```

Inside `( )` and `[ ]`, newlines are just whitespace, which is how you continue
a long expression:

```
weighted := (+/ prices * Float qty
              % +/ Float qty)
```

### Guards

*From BQN; the scalar-`Bool` check is Sila's addition.*

`cond ? result` returns `result` from the block if `cond` is true. If it's
false, execution continues with the next statement. `cond` must be a scalar
`Bool`, which is checked at compile time.

```
Bmi : (Float, Float) -> Sym := {[mass; height]
  b := mass % Sq height
  b < 18.5 ? `under
  b < 25   ? `normal
  `over
}
```

Guards work inside a scalar function, and lifting applies that function
across arrays. That makes them elementwise without a separate select
primitive:

```
Abs : Float -> Float := {[v] v < 0 ? -v ; v}
Abs 1 -2 3                     NB. 1 2 3
```

### Clauses

`;` separates clauses. A clause can start with its own argument list; a clause
without one reuses the argument list of the clause before it. The first clause
must have a list. If a clause doesn't fit the arguments (wrong valence, a pattern that doesn't match) or all
its guards fail, the next clause is tried. An ambivalent function has a
monadic and a dyadic clause:

```
Log : Float -> Float ; (Float, Float) -> Float := {
  [v] Ln v ;
  [base; v] Ln v % Ln base
}
```

`;` never separates statements; use a newline.

### Patterns

An argument list can hold patterns instead of plain names. A constructor
pattern takes a value of a user-defined type apart, and `(a; b)` takes a
fixed-size array apart:

```
Area : Shape -> Float := {
  [Circle r] 3.14159 * Sq r ;
  [Rect d]   */ d
}

Clamp : ([2]Float, Float) -> Float := {[(lo; hi); v] lo | hi & v}
0.0 1.0 Clamp 1.5              NB. 1.0
```

### Function arguments and modifiers

A Capitalized parameter has function role and can be applied. A lowercase
parameter is a value, even if it holds a function.

```
Apply : (Float -> Float, [n]Float) -> [n]Float := {[Fn; v] Fn v}
```

A modifier is a block bound to an `_adverb` or `_conjunction_` name. Its
argument list names the operands, and it returns a function block:

```
_twice : (a -> a) -> (a -> a) := {[Fn] {[v] Fn Fn v}}
_atop_ : (b -> c, a -> b) -> (a -> c) := {[Fn; Gn] {[v] Fn Gn v}}

Sq _twice 3.0                  NB. 81.0
```

## Loops

*From Futhark.*

Most code uses adverbs, which compile to parallel map, reduce and scan. For
inherently sequential work, `loop` is an expression that returns the final
state:

```
Triangle : Int -> Int := {[k] loop (acc := 0) for i < k do acc + i}
Log2     : Int -> Int := {[k] loop (n := 0) while (2 ^ n) < k do n + 1}
```

A multi-statement loop body is an immediate block:

```
loop (acc := 0) for i < n do {
  t := Sq i
  acc + t
}
```

## Uniqueness and in-place updates

*From Futhark.*

A `*` in a parameter type means the function **consumes** the argument: the
caller can't use it afterwards. The compiler checks this. In exchange, the
function can update the array in place, with no copy and no garbage collector:

```
Plot : ([k]I64, *[n]U32) -> *[n]U32 := {[points; pixels]
  pixels[points] <- 0xFFFFFFFF   NB. indices are an array: a scatter
  pixels
}
```

## Low-level programming

Fixed sizes such as `[8]U8` are stack or register values. Arrays sized at
runtime (`[n]U8`) are a pointer plus a length, so every allocation shows in a
type.

### `Bits`

`Bits` reinterprets an array as another type without copying. The total byte
sizes must match, which is checked at compile time:

```
Bswap : [n]U32 -> [n]U32 := {[words]
  bytes : [n, 4]U8 := Bits words
  Bits |' bytes                NB. reverse each 4-byte row, view it back
}
```

### `extern`

`extern` binds a C function. Arrays are passed as a pointer plus a length.

```
extern Write : ([n]U8, *World) -> *World := "sila_write_stdout"
```

### `*World`

*From Clean.*

I/O stays pure by threading a unique `*World` value through it. `World` has no
runtime representation; it only fixes the order of effects. The entry point is:

```
Main : *World -> *World
```

## Examples

```
NB. statistics
Sq     : Float -> Float                         := {[v] v * v}
Avg    : [n]Float -> Float                      := +/ % #
Var    : [n]Float -> Float                      := {[v] Avg (v - Avg v) ^ 2}
Norm   : [r, n]Float -> [r, n]Float             := {[m] m % +/'1 m}

NB. linear algebra
Dot    : ([n]Float, [n]Float) -> Float          := {[u; v] +/ u * v}
MatMul : ([m, k]Float, [k, n]Float) -> [m, n]Float := {[p; q] + p Dot/: + q}

NB. filtering: the result size is only known at runtime
Evens  : [n]Int -> [?k]Int                      := {[v] v @ & 0 = 2 ! v}
```

A complete program:

```
NB. hash.sila: FNV-1a hash of a byte string, printed as hex

extern Write : ([n]U8, *World) -> *World := "sila_write_stdout"

NB. hash a byte array down to one 32-bit number (FNV-1a).
NB. `/` walks the bytes left to right: hash is the result so far, starting
NB. from the seed on the left, and byte is the next one in line.
Fnv1a : [n]U8 -> U32 := {[bytes]
  2166136261 {[hash; byte] (hash Xor U32 byte) * 16777619}/ bytes
}

Hex : U32 -> [8]U8 := {[hash]
  nibbles := 15 And hash Shr 28 24 20 16 12 8 4 0
  "0123456789abcdef"[nibbles]
}

Main : *World -> *World := {[world]
  msg  := "hello, sila"
  line := (Hex Fnv1a msg) , "\n"
  line Write world
}
```

## Open questions

- **Size arithmetic:** only constant `+` and `*` on sizes for now. General size
  arithmetic, as in Remora's index types, may come later.

- **Memory for runtime-sized arrays and boxes:** arenas, reference counting
  (Futhark) or something else.

- **Unboxing:** explicit (`Open b`, as in Remora) or automatic inside adverbs.

- **User-defined types:** payload-less constructors, records, and packed or
  struct-of-arrays layout.

- **Loop state:** `loop` holds a single state value; several values of
  different types need tuples or records.

- **Raw pointers:** something like `Ptr U8` with `Load`/`Store` inside an
  `unsafe` block, for memory-mapped I/O.

- **Effects:** threading `*World` by hand may turn out to be tedious.

Concurrency is under construction.
