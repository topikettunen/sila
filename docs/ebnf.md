# EBNF

> **Note**: EBNF will be changed during the early phases of development, this
> is not final. See [syntax.md](syntax.md) for what the constructs mean.

Notation: `=` defines, `|` separates alternatives, `[ ]` is optional, `{ }`
repeats zero or more times, `( )` groups, `"..."` is a literal token.

## Lexical grammar

The lexer uses maximal munch: the longest token that matches wins, so `<=`,
`<-`, `:=`, `/:` and `':` are single tokens.

```
comment       = "NB." { any character except newline } ;
newline       = "\n" ;                     (* separates statements, except
                                              inside ( ) and [ ] *)

lower         = "a" .. "z" ;
upper         = "A" .. "Z" ;
letter        = lower | upper ;
digit         = "0" .. "9" ;
hexdigit      = digit | "a" .. "f" | "A" .. "F" ;

value-name    = lower { letter | digit | "_" } ;
function-name = upper { letter | digit | "_" } ;
adverb-name   = "_" letter { letter | digit } ;
conj-name     = "_" letter { letter | digit } "_" ;

reserved      = "NB" ;
keyword       = "type" | "extern" | "loop" | "for" | "while" | "do" ;

integer       = digit { digit } | "0x" hexdigit { hexdigit } ;
float         = digit { digit } "." digit { digit } [ exponent ]
              | digit { digit } exponent ;
exponent      = ( "e" | "E" ) [ "-" | "+" ] digit { digit } ;
number        = [ "-" ] ( integer | float ) ;
                (* "-" belongs to the number only when a digit follows
                   directly and whitespace, "(", "[", ";" or the start of
                   the line comes before it *)

string        = '"' { char | escape } '"' ;
escape        = "\n" | "\t" | "\\" | '\"' | "\x" hexdigit hexdigit ;
symbol        = "`" letter { letter | digit | "_" } ;

primitive     = "+" | "-" | "*" | "%" | "^" | "!" | "#" | "$" | ","
              | "&" | "|" | "<" | ">" | "<=" | ">=" | "=" | "<>"
              | "~" | "@" ;

adverb-glyph  = "/:" | "\:" | "':" | "/" | "\" | "'" [ integer ] ;
                (* "'" with digits directly after it is the rank adverb *)

punctuation   = "{" | "}" | "(" | ")" | "[" | "]" | ";" | ":" | ":="
              | "<-" | "->" | "?" ;
```

## Program

```
program       = { top-level newline } ;

top-level     = definition
              | signature
              | type-decl
              | extern-decl ;

type-decl     = "type" function-name ":=" variant { "|" variant } ;
variant       = function-name [ value-type ] ;

extern-decl   = "extern" function-name ":" fun-type ":=" string ;
```

## Statements

```
statement     = definition
              | signature
              | modification
              | guard
              | value-expr ;

definition    = any-name [ ":" type ] ":=" any-expr ;
signature     = any-name ":" type ;
modification  = value-name [ index ] "<-" value-expr ;
guard         = value-expr "?" value-expr ;

any-name      = value-name | function-name | adverb-name | conj-name ;
any-expr      = value-expr | function | train ;
                (* the role of any-expr must match the spelling of the
                   name being defined *)
```

## Expressions

Evaluation is right to left. The grammar is right-recursive: a function's
right argument is a whole `value-expr`, but its left argument is a single
`strand`.

```
value-expr    = strand
              | strand function value-expr        (* dyadic *)
              | function value-expr ;             (* monadic *)

strand        = subject { subject } ;             (* several subjects
                                                     form an array *)

subject       = number
              | string
              | symbol
              | value-name
              | "(" value-expr ")"
              | "(" value-expr ";" value-expr { ";" value-expr } ")"  (* list *)
              | immediate-block
              | loop-expr
              | subject index ;

index         = "[" value-expr { ";" value-expr } "]" ;
```

## Functions and modifiers

Modifiers bind tighter than function application and associate to the left:
`F _a _b` is `(F _a) _b`, and `F _c_ G _d_ H` is `(F _c_ G) _d_ H`.

```
function      = function-term { mod-op }
              | subject mod-op { mod-op } ;
                (* a subject is a function only once a modifier follows *)

mod-op        = modifier1 | modifier2 operand-term ;
operand-term  = function-term | subject ;         (* e.g. F _pow_ 3 *)

function-term = function-name
              | primitive
              | function-block
              | "(" function ")"
              | "(" train ")" ;

modifier1     = adverb-glyph | adverb-name ;
modifier2     = conj-name ;
```

## Trains

```
train         = fork
              | function fork ;                   (* atop: G H *)

fork          = function
              | ( function | strand ) function fork ;   (* F G H *)
```

A parenthesised group is a train if it holds two or more functions with no
value on the right, otherwise an ordinary expression. Like every role in
Sila, this is decided from spelling alone.

## Blocks

```
function-block  = "{" arg-list body { ";" clause } "}" ;
clause          = [ arg-list ] body ;            (* no list: reuse the
                                                    previous clause's *)
arg-list        = "[" pattern [ ";" pattern ] "]" ;  (* [right] or [left; right] *)

immediate-block = "{" body "}" ;

body            = statement { newline statement } ;

pattern         = value-name
                | function-name                    (* function parameter *)
                | number
                | string
                | symbol
                | function-name pattern            (* constructor *)
                | "(" pattern ";" pattern { ";" pattern } ")"  (* fixed-size array *)
                | "(" pattern ")" ;
```

A block whose first token after `{` (and any newlines) is `[` is a
`function-block`; any other block is an `immediate-block`. No statement starts
with `[`, so an argument list at the start of a clause is never ambiguous.

A modifier is a `function-block` bound to an `adverb-name` or `conj-name`; its
argument list names the operands. There are no anonymous modifier blocks.

## Loops

```
loop-expr     = "loop" "(" value-name ":=" value-expr ")"
                ( "for" value-name "<" value-expr
                | "while" value-expr )
                "do" value-expr ;
```

Inside `loop-expr`, the `<` after `for` is part of the loop syntax, and `do`
ends the `while` condition.

## Types

```
type          = fun-type { ";" fun-type }         (* ambivalent *)
              | value-type ;

fun-type      = param "->" value-type
              | "(" param "," param ")" "->" value-type ;

param         = value-name ":" value-type          (* size-binding *)
              | value-type ;

value-type    = [ "*" ] [ shape ] element-type      (* "*": unique *)
              | [ "*" ] [ shape ] "Box" value-type ;

shape         = "[" [ dim { "," dim } ] "]" ;
dim           = size
              | "?" value-name                     (* existential *)
              | "*" value-name ;                   (* shape variable *)
size          = size-atom [ ( "+" | "*" ) size-atom ] ;
size-atom     = integer | value-name ;

element-type  = function-name                      (* Int, F32, Shape ... *)
              | value-name ;                       (* type variable *)
```
