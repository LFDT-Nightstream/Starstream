---
sidebar_position: 2
---

# Starstream language specification

This document describes the specification of the Starstream language (syntax
and abstract semantics), as currently implemented. For planned future features,
see [Future specifications][future].

[future]: ./future-spec.md

## Grammar

This document provides a complete EBNF grammar specification for the IMP
(Imperative) language used in the Starstream DSL project. The grammar is written
using ISO EBNF notation—specifically parentheses with a trailing `?`
for optional groups—and follows literate programming principles (code embedded as
code blocks inside this markdown), where the documentation explains the language
structure alongside the formal grammar rules.

This document uses the following concepts for ensuring readability for both
humans and AI:

1. The grammar uses catalog rules (we do NOT cascade rules. Although this is
   easier to read for tools, it's harder to read for humans)
2. To handle ambiguity, we provide a separate, normative
   precedence/associativity table

This document assumes you took at least a university course on programming
languages, design and compilers. Therefore, we try and keep prose to a minimum
and prefer to bundle concepts in codeblocks where it makes sense.

### Grammar rules

Every comma-separated list accepts an optional trailing comma, spelled `","?`
in the rules below.

```ebnf
program ::= shebang? definition*

(* Definitions *)

definition ::=
  | contract_definition
  | import_definition
  | function_definition
  | struct_definition
  | enum_definition
  | utxo_definition
  | token_definition
  | abi_definition
  | test_definition

contract_definition ::= "contract" ";"

import_definition ::=
  | "import" "{" import_named_item ( "," import_named_item )* ","? "}" "from" import_source ";"
  | "import" identifier "from" import_source ";"

import_named_item ::= identifier ( "as" identifier )?

import_source ::=
  | identifier ":" identifier ( "/" identifier )?
  | string_literal

function_definition ::= ( function_export )? function

function_export ::=
  | "script"

function ::=
  "fn" identifier
  "(" ( function_parameter ( "," function_parameter )* ","? )? ")"
  ( "->" type_annotation )?
  block

function_parameter ::= ("pub")? identifier ":" type_annotation

event_parameter ::= "pub" identifier ":" type_annotation

struct_definition ::=
  "struct" identifier "{" struct_field ( "," struct_field )* ","? "}"

struct_field ::= identifier ":" type_annotation

enum_definition ::=
  "enum" identifier "{" enum_variant ( "," enum_variant )* ","? "}"

enum_variant ::= identifier ( enum_variant_tuple_payload | enum_variant_struct_payload )?

enum_variant_tuple_payload ::= "(" type_annotation ( "," type_annotation )* ","? ")"

enum_variant_struct_payload ::= "{" struct_field ( "," struct_field )* ","? "}"

(* At most one `storage` block is permitted per `utxo`, and storage field names must be unique. *)
utxo_definition ::=
  "utxo" identifier "{" utxo_part* "}"

utxo_part ::=
  | storage_utxo_part
  | fn_utxo_part
  | abi_impl_utxo_part

storage_utxo_part ::= "storage" "{" utxo_global* "}"

utxo_global ::= "let" "mut" identifier ":" type_annotation ";"

fn_utxo_part ::= ("main" | "pub")? function

abi_impl_utxo_part ::= "impl" identifier "{" impl_part* "}"

impl_part ::=
  | fn_impl_part

fn_impl_part ::= function

(* At most one `storage` block is permitted per `token`, and storage field names must be unique. *)
token_definition ::=
  "token" identifier "{" token_part* "}"

token_part ::=
  | storage_token_part
  | fn_token_part
  | abi_impl_token_part

storage_token_part ::= "storage" "{" token_global* "}"

token_global ::= ("indexed")? "let" "mut" identifier ":" type_annotation ";"

fn_token_part ::= ("mint" | "burn" | "pub")? function

abi_impl_token_part ::= "impl" identifier "{" impl_part* "}"

abi_definition ::=
  "abi" identifier "{" abi_part* "}"

abi_part ::=
  | event_definition
  | effect_definition
  | abi_fn_declaration

event_definition ::=
  "event" identifier "(" ( event_parameter ( "," event_parameter )* ","? )? ")" ";"

effect_definition ::=
  "effect" identifier "(" ( function_parameter ( "," function_parameter )* ","? )? ")" ( "->" type_annotation )? ";"

(* Implementors in `impl Abi { ... }` must match `pub` modifiers with this declaration. *)
abi_fn_declaration ::=
  "fn" identifier "(" ( function_parameter ( "," function_parameter )* ","? )? ")" ( "->" type_annotation )? ";"

test_definition ::=
  "test" ( string_literal )? block

(* Type syntax *)

type_annotation ::=
  | scoped_name ( "<" type_annotation ( "," type_annotation )* ","? ">" )?
  | tuple_type

(* Anonymous tuple type. Always at least two elements: `()` is the unit
   type and `(A)` is not valid syntax. *)
tuple_type ::= "(" type_annotation "," type_annotation ( "," type_annotation )* ","? ")"

(* Blocks and statements *)

block ::= "{" statement* ( expression )? "}"

statement ::=
  | variable_declaration
  | assignment
  | while_statement
  | return_statement
  | resume_statement
  | try_with_statement
  | expression_statement

variable_declaration ::= "let" ("pub")? ("mut")? pattern (":" type_annotation)? "=" expression ( "else" block )? ";"

assignment ::= identifier "=" expression ";"

while_statement ::= "while" "(" expression ")" block

return_statement ::= "return" ( expression )? ";"

resume_statement ::= "resume" ";"

try_with_statement ::=
  "try" block
  ( "with" scoped_name "(" ( effect_handler_param ( "," effect_handler_param )* ","? )? ")" block )*

effect_handler_param ::= identifier | "_"

expression_statement ::= expression ";"

(* Expressions *)

expression ::=
  | postfix_expression
  (* High to low precedence *)
  | unary_expression
  | multiplicative_expression
  | additive_expression
  | shift_expression
  | bitwise_and_expression
  | bitwise_xor_expression
  | bitwise_or_expression
  | comparison_expression
  | equality_expression
  | logical_and_expression
  | logical_or_expression

(* Postfix expressions: function calls and field access.
   The callee of a call (after peeling grouping parentheses) must be a
   `scoped_name` or a `field_access`. *)
postfix_expression ::= primary_expression ( arguments | field_access )*

arguments ::= "(" ( expression ( "," expression )* ","? )? ")"

field_access ::= "." identifier

(* Primary expressions are those outside the precedence table *)
primary_expression ::=
  | "(" expression ")"
  | tuple_expression
  | scoped_name
  | integer_literal
  | boolean_literal
  | unit_literal
  | struct_constructor
  | disclose_expression
  | emit_expression
  | raise_expression
  | runtime_expression
  | error_expression
  | yield_expression
  | block
  | if_expression
  | match_expression

scoped_name ::= identifier ( "::" identifier )*

(* Anonymous tuple. Always at least two elements: `(expression)` is a
   grouping and `()` is the unit literal. *)
tuple_expression ::= "(" expression "," expression ( "," expression )* ","? ")"

struct_constructor ::= scoped_name "{" ( struct_field_initializer ( "," struct_field_initializer )* ","? )? "}"

struct_field_initializer ::= identifier ":" expression

disclose_expression ::= "disclose" "(" expression ")"

emit_expression ::= "emit" scoped_name arguments

raise_expression ::= "raise" scoped_name arguments

runtime_expression ::= "runtime" scoped_name arguments

error_expression ::= "error"

yield_expression ::= "yield" "(" ( identifier ( "," identifier )* ","? )? ")"

if_expression ::= "if" if_condition block ( "else" "if" if_condition block )* ( "else" block )?

if_condition ::=
  | "(" expression ")"
  | identifier "is" identifier

(* Bare struct constructors are disallowed at the top level of a `match`
   scrutinee so `match x {}` parses as an empty match; parenthesize struct
   literals as `match (MyStruct { x: 1 }) { ... }`. *)
match_expression ::= "match" expression "{" ( match_arm ( "," match_arm )* ","? )? "}"

match_arm ::= pattern "=>" block

pattern ::=
  | "_"
  | integer_literal
  | boolean_literal
  | unit_literal
  | struct_pattern
  | tuple_pattern
  | anonymous_tuple_pattern
  | scoped_name

struct_pattern ::= scoped_name "{" ( struct_field_pattern ( "," struct_field_pattern )* ","? )? "}"

struct_field_pattern ::=
  | identifier ":" pattern
  | identifier

(* Enum variant pattern with a tuple-style payload, e.g. `Ok(value)`. *)
tuple_pattern ::= scoped_name "(" ( pattern ( "," pattern )* ","? )? ")"

(* Anonymous tuple pattern. Always at least two elements. *)
anonymous_tuple_pattern ::= "(" pattern "," pattern ( "," pattern )* ","? ")"

unary_expression ::= ("-" | "!") expression

multiplicative_expression ::= expression ( "*" | "/" | "%" ) expression

additive_expression ::= expression ( "+" | "-" ) expression

shift_expression ::= expression ( "<<" | ">>" ) expression

bitwise_and_expression ::= expression "&" expression

bitwise_xor_expression ::= expression "^" expression

bitwise_or_expression ::= expression "|" expression

comparison_expression ::= expression ( "<" | "<=" | ">" | ">=" ) expression

equality_expression ::= expression ( "==" | "!=" ) expression

logical_and_expression ::= expression "&&" expression

logical_or_expression ::= expression "||" expression

(* Literals and other terminals *)

(* Standalone `_` is reserved as a wildcard token and is not a valid identifier.
   Names starting with `_` followed by more characters (e.g. `_0`, `_foo`, `__`)
   are valid identifiers. *)
identifier ::= [a-zA-Z][a-zA-Z0-9_]* | "_" [a-zA-Z0-9_]+

(* Prefixed forms take precedence over the decimal form. *)
integer_literal ::=
  | [0-9]+
  | "0x" [0-9a-fA-F]+
  | "0o" [0-7]+
  | "0b" [01]+

boolean_literal ::= "true" | "false"

unit_literal ::= "(" ")"

(* Quoted string used only as an `import_source`. Backslash-escapes are
   limited to `\\`, `\"`, `\n`, `\r`, `\t`. *)
string_literal ::= '"' ( [^"\\] | "\\" ["\\nrt] )* '"'
```

Definitions live exclusively at the program (module) scope. Statements appear
inside blocks (function bodies, control-flow branches, etc.) and cannot occurat the top level.

`type_annotation` names reuse the type declarations defined elsewhere in this
spec (e.g., `i64`, `bool`, `CustomType`). Structured annotations nest
additional `type_annotation` instances: generic parameters between `<…>` and
anonymous tuples between `(…)`, as described in the [Types](#types) section.
Record and enum shapes must first be declared via `struct`/`enum` definitions
before they can be referenced.

The following reserved words may not be used as identifiers:

- `let`
- `pub`
- `mut`
- `if`
- `else`
- `while`
- `true`
- `false`
- `fn`
- `return`
- `resume`
- `struct`
- `enum`
- `match`
- `abi`
- `emit`
- `error`
- `import`
- `from`
- `as`
- `raise`
- `runtime`
- `disclose`
- `is`
- `yield`
- `try`
- `with`
- `_` (reserved as a wildcard in patterns and effect handler parameter lists)

The other words in the grammar are contextual keywords: `burn`, `contract`,
`effect`, `event`, `impl`, `indexed`, `main`, `mint`, `script`, `storage`,
`test`, `token` and `utxo`. They appear only in places where an identifier
can't, such as the start of a definition or inside a `utxo`, `token` or `abi`
body, so they are still valid identifiers elsewhere.

<!--
  NOTE: When updating this grammar, also update:
  - the [canonical parser](../starstream-compiler/src/parser/).
  - the [Tree-sitter grammar](../tree-sitter-starstream/grammar.js).
  - the [VSC language configuration](../vscode-starstream/language-configuration.json).
-->

### Comments and whitespace

Comments and whitespace may appear between terminal tokens.

- A shebang (`#!...`) is permitted only at byte offset 0 of a source file and
  must end with a line feed (`\n`, U+000A).
- `/*` starts a comment that ends at the first `*/` (no nesting).
- `//` starts a comment that ends strictly at a line feed (`\n`, U+000A) or EOF
  (not bare `\r` or Unicode line separators such as U+2028/U+2029).
- `///` starts a doc comment that ends strictly at a line feed (`\n`, U+000A) or
  EOF. Multiple consecutive `///` lines form a single doc block. Doc comments
  attach to the definition immediately following them and are displayed in IDE
  hover information.
- `#!` at the start of a program starts a comment that ends at a new line.

### Doc comments

Doc comments use the `///` prefix and document the definition that follows:

```starstream
/// Adds two integers and returns their sum.
fn add(a: i64, b: i64) -> i64 {
    a + b
}

/// A point in 2D space.
struct Point {
    x: i64,
    y: i64,
}
```

The content after `/// ` (including the optional space) is extracted and
displayed in IDE hover tooltips above the type information.

### Precedence and associativity

| Precedence   | Operator             | Associativity | Description        |
| ------------ | -------------------- | ------------- | ------------------ |
| 12 (highest) | `.`, `()`            | Left          | Field access, Call |
| 11           | `!`, `-`             | Right         | Unary operators    |
| 10           | `*`, `/`, `%`        | Left          | Multiplicative     |
| 9            | `+`, `-`             | Left          | Additive           |
| 8            | `<<`, `>>`           | Left          | Bitwise shift      |
| 7            | `&`                  | Left          | Bitwise AND        |
| 6            | `^`                  | Left          | Bitwise XOR        |
| 5            | `\|`                 | Left          | Bitwise OR         |
| 4            | `<`, `<=`, `>`, `>=` | Left          | Comparison         |
| 3            | `==`, `!=`           | Left          | Equality           |
| 2            | `&&`                 | Left          | Logical AND        |
| 1 (lowest)   | `\|\|`               | Left          | Logical OR         |

## Types

### Built-in integer types

| Type  | Signed | Bits | Min                  | Max                  |
| ----- | ------ | ---- | -------------------- | -------------------- |
| `i8`  | yes    | 8    | -128                 | 127                  |
| `i16` | yes    | 16   | -32768               | 32767                |
| `i32` | yes    | 32   | -2147483648          | 2147483647           |
| `i64` | yes    | 64   | -9223372036854775808 | 9223372036854775807  |
| `u8`  | no     | 8    | 0                    | 255                  |
| `u16` | no     | 16   | 0                    | 65535                |
| `u32` | no     | 32   | 0                    | 4294967295           |
| `u64` | no     | 64   | 0                    | 18446744073709551615 |

### Other built-in types

- `()` - unit type with one value, `()`
- `bool` - boolean type with two values, `true` and `false`
- `(A, B)` - anonymous tuple types with two or more elements. Tuple values are
  written `(a, b)` and destructured with tuple patterns in `match` arms.
  There are no one-element tuples: `(A)` is not valid type syntax and `(a)` is
  a parenthesized expression.
- `Option<T>` - generic type with `None` and `Some(T)` variants
- `Result<T, E>` - generic type with `Ok(T)` and `Err(E)` variants
- `Utxo` - handle to a Utxo of unknown contract and ABI

### User-defined types

- `struct Foo` syntax declares record types
- `enum Foo` syntax declares variant types
- `utxo Foo` syntax declares Utxo handle types of known contract but unknown ABI
  - `main fn` items within the `utxo` block act as this type's constructors
  - Can be unconditionally upcast to the root `Utxo` handle
  - Can attempt to downcast from the root `Utxo` handle: `Foo::downcast(u)`
    returns `Option<Foo>`, which is `None` if `u` is not a `Foo`.
    `downcast` is reserved, so neither a `main fn` nor a `mint fn` can be
    named `downcast`.
  - Both casts borrow the handle and give a new handle to the same Utxo
    (see [Handle ownership](#handle-ownership)).
- `token Foo` syntax declares a token type. A `token` block bundles storage
  fields (optionally `indexed`), one or more `mint` functions, zero or more
  `burn` functions, zero or more `pub` methods, an `impl Token { … }` block
  (with `attach`/`detach`), and ordinary functions.
  - `mint fn` items act as this type's constructors (analogous to a `utxo`'s
    `main fn`); each produces a handle to the newly minted token.
  - `burn fn` items are called on a handle of the token type and consume it:
    `t.burn(amount)`. A `burn fn` takes the token first, then its declared
    parameters, which may be values or handles like a `mint fn`'s.
  - `pub fn` items are methods called on a handle of the token type, not on a
    root `Token`: `t.amount()`. They borrow the token, so the handle stays
    usable, and can read and write its storage. Their names must not conflict
    with another function of the `token`, and they can neither take nor return
    a handle of their own token type.
  - The `attach` and `detach` functions of the `impl Token` block are hooks:
    the runtime calls them when a token is attached to or detached from a
    Utxo.
  - `t.attach(u)` moves the token `t`, a `Token` or a handle of any token
    type, onto the Utxo `u` and calls the token's `attach` hook with `u`. It
    traps if the hook makes `u`'s `main fn` return.
  - `Foo::detach(u)` takes the `Foo` most recently attached to `u` off it,
    calls its `detach` hook with `u` and returns it as `Option::Some(Foo)`, or
    returns `Option::None` if no `Foo` is attached to `u`. The other tokens
    attached to `u` stay attached in the same order, and none of their code
    runs. A root `Token` cannot be detached without naming its type.
  - In both, `u` is a `Utxo`, a handle of any `utxo` type or a UTXO ABI
    handle, and is borrowed. They are not method invocations of `u`: they
    also work while a method of `u` is active, but then a hook that calls a
    method of `u` traps.
  - The hooks themselves cannot attach or detach tokens: calling `attach` or
    `detach` in a hook body is a type error (E0073), and the runtime traps on
    any such call made by the hook, also through a plain function it calls.
    The holder passed to a hook is borrowed: there it can only be used as a
    method receiver, an `is` operand or a `downcast` operand, and any other
    use is a type error (E0072).
  - Casts to and from the root `Token` handle move the handle, unlike those
    of a `utxo`: the upcast is unconditional, and `Foo::downcast(t)` returns
    `Result<Foo, Token>`, whose `Err` holds the original handle.
  - A token's `mint fn` cannot take a handle of its own token type, also
    nested in a struct, tuple or enum: such a `mint fn` is a type error
    (E0071), and a contract with one fails to load.
  - A `mint fn`, `burn fn` or `pub fn` cannot be named `attach` or `detach`
    (E0002), which the token's `impl Token` block defines.

No user-defined generics at this time.

### Handle ownership

There is at most one handle to each token: `Token` and `token` handles are
moved, never duplicated. `Utxo` and `utxo` handles are moved too, but casting
one gives a new handle, so there can be several handles to one Utxo.

- Every use of a handle by value moves it, except a Utxo cast (see below):
  passing it as a function argument, whatever the callee (script, UTXO or
  token method, `main fn`, `mint fn`, plain function, or effect), binding it
  to another variable, returning it, or casting a token. Burning a token with
  a `burn fn` moves it too, and so does attaching it with `t.attach(u)`.
- The receiver of a UTXO method call (`u.foo()`), the Utxo `u` in
  `t.attach(u)` and `Foo::detach(u)`, the operand of an `is` test and the
  operand of a Utxo cast are borrowed and remain usable. A Utxo cast is
  `Foo::downcast(u)` or the implicit upcast of a `Foo` used where a `Utxo` is
  expected: passed as an argument, bound or assigned to a `Utxo` variable, or
  returned as a `Utxo`. It gives a new handle to the same Utxo.
- The arguments of a method call must not move or reassign the variable the
  method is called on: the call then traps, or runs on the variable's new
  handle. Nor may they move the handle that a receiver given as an `if`,
  `match` or block yields: the call then traps, or runs on another handle
  created in the arguments.
- Handles may also be nested in a struct, tuple or enum. A plain function
  may take and return any such type, and a script may take any such type.
- The type checker does not track moves. Moving a handle out of a local
  variable leaves an invalid handle in the variable, and using the variable
  afterwards traps at run time. Moving a struct, tuple or enum value out of
  a local variable, also to match on it or destructure it with `let`,
  likewise invalidates every handle it holds there, and moving a struct
  field out of a local variable invalidates the handles held in that
  field. Moving such a value again does not trap by itself; using one of
  its handles does.
- A `main fn` keeps its parameters and local variables in storage while
  suspended at a `yield`, and storage cannot hold handles (E0070). So none of
  them that holds a handle can be in scope at a `yield`, even if its handle was
  moved out before.

### Structural typing rules

- Struct and enum definitions introduce canonical shapes, but names are merely aliases; two independently-declared structs with the same fields — same names, same types, in the same declaration order — are interchangeable.
- Type annotations refer to those named definitions. Shapes are compared in declaration order; no reordering or canonicalization is performed, so the same field set declared in a different order is a different shape.
- Unification succeeds for records when both sides declare the same field names in the same order and each corresponding field type unifies. A similar rule holds for enums, matching variant names, variant order, and payload arity/type.
- Tuples are purely structural: two tuple types unify when they have the same number of elements and each corresponding element type unifies. Tuples do not unify with records.
- Pattern matching and field access operate on these shapes; renaming a type but keeping its layout requires no code changes.

## Contracts

Any `.star` file that contains a bare `contract;` declaration is a **codegen
entry point**. The marker may appear anywhere at the top level of the file;
the formatter sorts it to the top.

```starstream
contract;

script fn run() -> i64 {
    42
}
```

Files without `contract;` are *helpers* — reusable functions and types that
contracts pull in via path imports.

**One workspace, one module graph.** The scan-based CLI commands
(`check`, `docs`, `build`) and the language server build a **single
workspace-wide module graph** over every `.star` file they find (including
files transitively pulled in by path imports). Type-checking runs **once**
across that whole graph, so a helper shared by two contracts is parsed and
checked exactly once. Code generation then runs once per `contract;` node,
walking only the subgraph reachable from that contract.

The `starstream wasm` command is the exception: it always builds a
single-file mini-graph rooted at the file you point it at, treating that
file as the contract regardless of whether it declares `contract;`.

**Cross-contract imports are not supported yet.** Any edge in the graph
whose *target* declares `contract;` is rejected, with an error pointing at
the import statement that created the edge — whether the importer is itself
a contract or a helper doesn't matter.

**Orphan helpers** (files with no `contract;` that aren't reached by any
contract's import chain) still participate in the workspace graph as loose
nodes. They're type-checked along with everything else, so editors get
real-time diagnostics on them even before they're imported anywhere. They
just produce no wasm output.

> For the user-facing commands that drive this model
> (`starstream wasm`/`check`/`docs`/`build`/`lsp`), see [CLI](./cli.md).

### Tests

Each file in a contract may have one or more `test` blocks, optionally named,
which contribute to the contract's list of tests. A contract which has tests
also produces a `.test.wasm` file which imports the main contract and has a
function for each test which can be executed to run the test.

## Imports

Imports bring external functions into scope from WIT-style interface paths or
from another `.star` file in the project via path imports.

The available import styles are [named imports](#named-imports) and [namespace imports](#namespace-imports).

The available import sources are:

- `starstream:std` - Starstream builtins known to the compiler.
  - `/cardano` - functions expected to be available when hosted on Cardano.
- `"./relative/path.star"` - another `.star` file in the project (see
  [`.star` path imports](#star-path-imports)).

### Named imports

Named imports bring specific functions into the local scope:

```starstream
import { blockHeight } from starstream:std/cardano;
import { foo, bar as baz } from starstream:std/utils;
```

The imported functions can be called directly by name. Functions can be renamed using `as`.

### Namespace imports

Namespace imports bring all functions from an interface under a namespace alias:

```starstream
import cardano from starstream:std/cardano;
```

Functions are accessed using namespace-qualified syntax: `cardano::blockHeight()`.

### `.star` path imports

A path import references another `.star` file by a quoted relative path,
resolved against the *importing* file's directory. The `.star` extension is
required.

```starstream
import { add, Point } from "./helpers/math.star";
import math from "./helpers/math.star";
import { foo } from "../shared/util.star";
```

#### Resolution rules

- Paths must be relative, starting with `./` or `../`. Absolute paths and bare module names are rejected.
- Paths are resolved relative to the directory of the importing file.

#### Import visibility

- Named imports are strict: only the names listed in `{ ... }` are visible to
  the importing module. Other top-level definitions in the target file are
  not implicitly accessible.
- Namespace imports expose top-level elements of the target file under
  the alias (e.g., `math::add(...)`).

#### Module graph and cycles:

- For each contract entry, the compiler builds a directed graph of the
  `.star` files reachable through its path imports. The graph is
  topologically sorted before type-checking, so dependencies are processed
  before their dependents.
- Cycles in the path-import graph are a hard compile error.

- Every `script fn` reachable from a contract's entry is exported as a
  transaction root in that contract's wasm - whether it's declared in the
  entry file itself or in one of its helpers. If you wrote `script fn`,
  you meant to expose it; the compiler honors that.

### Effect annotations

Some imported functions have effect annotations that require special call syntax:

- **Runtime functions** are implemented by the language runtime as host functions (FFI calls) and must be called with the `runtime` keyword:
  ```starstream
  let height = runtime blockHeight();
  let height = runtime cardano::blockHeight();
  ```

- **Effectful functions** raise effects that can be caught, handled, and resumed by effect handlers. They must be called with the `raise` keyword:
  ```starstream
  let result = raise someEffectfulFunction();
  ```

Calling an effectful or runtime function without the appropriate keyword is a type error.

## Functions

- Functions bind a name to a parameterized block at module scope.
- All parameters must carry an explicit type annotation, and formal parameter names must be unique within each function, method, event, or effect (E0068).
- Function parameters may optionally be marked `pub` (`pub name: Type`) to indicate non-secrecy (witness protection program).
- The declared return type is optional; when omitted the function returns the `Unit` type (`()`).
  - Utxo `main fn`s may not manually specify a return type. Their body must `yield` to yield or return to consume the Utxo. Callers see their return type as being a handle to the created Utxo.
- The body block may terminate with a tail expression (no trailing semicolon). That expression becomes the implicit return value when no explicit `return` is executed.
- `return` statements exit the current function early. `return;` returns the unit value, while `return <expr>;` returns the expression's value.
- `resume` statements (valid only inside a `utxo`) transfer control flow back to the `yield` point the Utxo was previously suspended at.
- Parameter and return annotations participate in the Hindley–Milner inference engine; they constrain the inferred types of the body expressions.
- Blocks that end without an explicit `return` or tail expression evaluate to unit.

Example:

```star
fn some_function(a: i64, b: i64) -> i64 {
  if (a > b) {
    return a;
  }

  a + b
}
```

### Function visibility

All functions are visible within the module they are defined. By default,
functions are private to the module. The `fn` keyword can be preceded by a
visibility modifier:

- `script fn` exports a coordination script. It can be the root of a transaction
  or called by another coordination script.

## Scopes

- Every expression exists within a stack of scopes, in the traditional static scoping sense.
- Each scope has a table of variables, identified by name and having a static type and a current value.
- Syntactic blocks (curly braces) introduce new scopes.

## Statements

- `if` statements evaluate their condition, require it to be a boolean, and branch in the obvious way.
- `while` expressions loop in the obvious way.
- Blocks introduce a new child scope for `let` statements.
- `let` statements match their initializer against a pattern and add every
  binding introduced by that pattern to the current scope. Without an `else`
  block, the pattern must be irrefutable (exhaustive for the initializer's
  type). A refutable pattern requires `else { ... }`, and every path through
  that fallback block must diverge with `return` or `resume` so the bindings
  are guaranteed to exist after the statement.
  - For example, `let (left, right) = pair;` is irrefutable, while
    `let Result::Ok(value) = result else { return; };` handles the other enum
    variant explicitly.
  - Local `let` and `let mut` bindings are monomorphic: polymorphic values such as `Option::None` are constrained at their first instantiation rather than generalized into a polymorphic scheme.
  - Bare identifiers in patterns always introduce fresh lexical bindings (shadowing module-level functions, events, and effects). Enum unit variants must be qualified (`Enum::Variant`).
  - Variables may be integers (`i8`, `i16`, `i32`, `i64`, `u8`, `u16`, `u32`, `u64`), booleans, structs, or enums.
  - `let pub name = expr;` and `let pub mut name = expr;` require `expr` to already be public, or explicitly disclosed via `disclose(expr)`.
- Assignment statements look up a variable in the stack of scopes and change its current value to the result of evaluating the right-hand side.
  - Assigning to any public target (including `storage`) requires a public RHS; use `disclose(...)` when assigning private values into a public binding.
  - Reads from `storage` bindings are already on the public side.

## Expressions

- Integer literals are polymorphic: an unadorned numeric literal like `42` adopts the integer type determined by context (e.g. a type annotation or function parameter type). When no context constrains the type, the literal defaults to `i64`. A compile-time error is emitted if the literal value does not fit in the resolved type (e.g. `let x: i8 = 300` is an error).
- A unary `-` applied directly to an integer literal makes a negative literal, which must fit as a negative value: `let x: i8 = -128` is allowed and `let x: i8 = -129` is an error. Parentheses in between leave the literal on its own, so `let x: i8 = -(128)` is an error because `128` does not fit in `i8`.
- Integer literals may be written in decimal (`42`), hexadecimal (`0xFF`), octal (`0o17`), or binary (`0b1010`) notation. The notation only affects how the literal is written (and how the formatter prints it back); the value and typing rules are identical across notations.
- Boolean literals work in the obvious way.
- Struct literals `TypeName { field: expr, ... }` evaluate each field expression once and produce a record value. Field names must be unique; order is irrelevant.
- Tuple expressions `(a, b, ...)` evaluate their elements left-to-right and produce a tuple value. Tuples are destructured with anonymous tuple patterns in `match` arms; there is no positional field access.
- Enum constructors use `TypeName::Variant` with a previously declared enum name. Tuple-style payloads evaluate left-to-right and are stored without reordering.
- Field accesses evaluate the receiver, ensure it is a struct value, then project the requested field. Accessing a missing field is a type error. Methods on `utxo`, `token`, and ABI handles can only be invoked with call syntax (`h.method(...)`), not read as standalone field values.
- `match` expressions evaluate the scrutinee first, then test arms sequentially. The first pattern whose shape matches the scrutinee executes. Pattern matching is exhaustive: all possible cases must be covered, and unreachable patterns are reported as errors. For bounded integer types (e.g. `u8`), covering every value in the type's finite range is exhaustive without requiring a wildcard arm. The wildcard pattern `_` matches any value without introducing a binding.
- Function calls `f(arg1, arg2, ...)` evaluate the callee (which must be a function name), then evaluate arguments left-to-right, then execute the function body with parameters bound to argument values. The call expression evaluates to the function's return value.
- Emit expressions `emit EventName(arg1, arg2, ...)` emit an event declared in an `abi` block. The event name must refer to an event definition in scope. Arguments are evaluated left-to-right and typechecked against the event's parameter types. The expression's type is always `()` (Unit). Unknown event names are type errors.
- Events cannot carry handles: an event parameter holding a `Utxo`, `Token`, `utxo` type, `token` type or ABI value, even nested in a struct, tuple or enum, is a type error (E0065), and a contract with such an event fails to link.
- Namespace-qualified calls `namespace::function(args...)` call a function from an imported namespace. The namespace must have been imported via `import namespace from ...;`.
- `disclose(expr)` converts `expr` to the public visibility side without changing its static type. If `expr` is already public, the wrapper is redundant and should be removed.
- `raise expr` wraps an effectful function call. The inner expression must be a call to an effectful function. Using `raise` on a non-effectful call is a type error.
- Effect handlers (`try { ... } with Effect(params...) { ... }`) run in an isolated local scope and cannot access enclosing local variables or storage fields (E0069). Pass needed values through the effect's parameters or return values from the handler.
- `runtime expr` wraps a runtime function call. Runtime functions access runtime-only information (e.g., block height) and must be explicitly marked at the call site. Using `runtime` on a non-runtime call is a type error.
- Variable names refer to a `let` declaration earlier in the current scope or
  one of its parents, but not child scopes.
- Arithmetic operators: `+`, `-`, `*`, `/`, `%` work over integers of the same type.
  - Both operands must have the same integer type; cross-type arithmetic (e.g. `i32 + i64`) is a type error.
  - The supported integer types and their ranges are:
  - Integer overflow and underflow is checked at runtime and traps.
  - `/` and `%` are floored for signed types. `%` has the same sign as the divisor.
  - For unsigned types, `/` and `%` are standard unsigned division and remainder.
- Bitwise operators: `&`, `^`, `|`, `<<`, `>>` work over integers of the same type.
  - Both operands must have the same integer type; cross-type or boolean bitwise operations are type errors.
  - `&`, `^`, `|` perform two's-complement bit-level AND, XOR, and OR over the type's bit width and never trap.
  - `<<` (shift left) and `>>` (shift right) trap at runtime if the right-hand shift count is `< 0` or `>= bit_width(T)` in checked mode (or mask the shift count modulo `bit_width(T)` in wrapping mode).
  - `<<` shifts left and truncates high bits to `bit_width(T)`.
  - `>>` performs an arithmetic (sign-extending) right shift on signed integers (`i8`..`i64`) and a logical (zero-extending) right shift on unsigned integers (`u8`..`u64`).
- Unary `-` applies to signed integers only. Negating an unsigned integer is a type error. Unary `!` applies to booleans.
- Comparison operators: `==`, `!=`, `<`, `>`, `<=`, `>=` accept (integer, integer) of the same type or (boolean, boolean) and
  produce booleans.
- The boolean operators `!`, `&&`, `||` accept booleans and produce
  booleans.
  - `&&` and `||` are short-circuiting.
- Structural records/enums are compared by shape, not name. Two structs with identical fields declared in the same order are interchangeable; enum variants must likewise line up by name, declaration order, and payload shape.
- `yield` expressions mark points where a Utxo's execution can be suspended to the ledger.
  They are only valid inside Utxo `main fn`s.
- UTXO and token `storage` blocks — as well as locals kept alive across a `yield` in `main fn` — cannot hold resource handles (`Utxo`, `Token`, concrete `utxo`/`token` types, or ABI handles), even nested in structs, tuples, or enums (E0070).
- Narrowing a UTXO handle with `if x is MyAbi { ... }` grants at most one method call per check, tracked across aliases; calling a narrowed handle inside a `while` loop requires re-checking `if x is MyAbi` inside the loop (E0049). The call checks again that the UTXO has the method, after evaluating its arguments, and traps if it does not.
- Every `utxo` declaration within a single contract (including across non-`contract;` helper modules reachable from the same contract entry) must have a unique name (E0012). Separate contracts may define UTXOs with the same name.

| Syntax rule                 | Type rule                                                                                        | Value rule                        |
| --------------------------- | ------------------------------------------------------------------------------------------------ | --------------------------------- |
| integer_literal             | $\dfrac{}{Γ ⊢ integer\ literal : Int}$ where $Int$ is inferred from context, defaulting to $i64$ | Polymorphic integer literal       |
| boolean_literal             | $\dfrac{}{Γ ⊢ boolean\ literal : bool}$                                                          | Boolean literal                   |
| identifier                  | $\dfrac{ident : T ∈ Γ}{Γ ⊢ ident : T}$                                                           | Refers to `let` in scope          |
| (expression)                | $\dfrac{Γ ⊢ e : T}{Γ ⊢ (e) : T}$                                                                 | Identity                          |
| !expression                 | $\dfrac{Γ ⊢ e : bool}{Γ ⊢\ !e : bool}$                                                           | Boolean inverse                   |
| -expression                 | $\dfrac{Γ ⊢ e : Int,\ Int\ signed}{Γ ⊢ -e : Int}$                                                | Signed integer negation           |
| expression \* expression    | $\dfrac{Γ ⊢ lhs : Int ∧ Γ ⊢ rhs : Int}{Γ ⊢ lhs * rhs : Int}$                                     | Integer multiplication            |
| expression / expression     | $\dfrac{Γ ⊢ lhs : Int ∧ Γ ⊢ rhs : Int}{Γ ⊢ lhs / rhs : Int}$                                     | Integer division                  |
| expression % expression     | $\dfrac{Γ ⊢ lhs : Int ∧ Γ ⊢ rhs : Int}{Γ ⊢ lhs\ \%\ rhs : Int}$                                  | Integer remainder                 |
| expression + expression     | $\dfrac{Γ ⊢ lhs : Int ∧ Γ ⊢ rhs : Int}{Γ ⊢ lhs + rhs : Int}$                                     | Integer addition                  |
| expression - expression     | $\dfrac{Γ ⊢ lhs : Int ∧ Γ ⊢ rhs : Int}{Γ ⊢ lhs - rhs : Int}$                                     | Integer subtraction               |
| expression &lt;&lt; expression | $\dfrac{Γ ⊢ lhs : Int ∧ Γ ⊢ rhs : Int}{Γ ⊢ lhs \ll rhs : Int}$                                | Bitwise shift left                |
| expression &gt;&gt; expression | $\dfrac{Γ ⊢ lhs : Int ∧ Γ ⊢ rhs : Int}{Γ ⊢ lhs \gg rhs : Int}$                                | Bitwise shift right               |
| expression &amp; expression | $\dfrac{Γ ⊢ lhs : Int ∧ Γ ⊢ rhs : Int}{Γ ⊢ lhs\ \&\ rhs : Int}$                                  | Bitwise AND                       |
| expression ^ expression     | $\dfrac{Γ ⊢ lhs : Int ∧ Γ ⊢ rhs : Int}{Γ ⊢ lhs \oplus rhs : Int}$                                | Bitwise XOR                       |
| expression \| expression    | $\dfrac{Γ ⊢ lhs : Int ∧ Γ ⊢ rhs : Int}{Γ ⊢ lhs\ \|\ rhs : Int}$                                  | Bitwise OR                        |
| expression < expression     | $\dfrac{Γ ⊢ lhs : Int ∧ Γ ⊢ rhs : Int}{Γ ⊢ lhs < rhs : bool}$                                    | Integer less-than                 |
|                             | $\dfrac{Γ ⊢ lhs : bool ∧ Γ ⊢ rhs : bool}{Γ ⊢ lhs < rhs : bool}$                                  | See [truth tables]                |
| expression &lt;= expression | $\dfrac{Γ ⊢ lhs : Int ∧ Γ ⊢ rhs : Int}{Γ ⊢ lhs <= rhs : bool}$                                   | Integer less-or-equal             |
|                             | $\dfrac{Γ ⊢ lhs : bool ∧ Γ ⊢ rhs : bool}{Γ ⊢ lhs <= rhs : bool}$                                 | See [truth tables]                |
| expression > expression     | $\dfrac{Γ ⊢ lhs : Int ∧ Γ ⊢ rhs : Int}{Γ ⊢ lhs > rhs : bool}$                                    | Integer greater-than              |
|                             | $\dfrac{Γ ⊢ lhs : bool ∧ Γ ⊢ rhs : bool}{Γ ⊢ lhs > rhs : bool}$                                  | See [truth tables]                |
| expression >= expression    | $\dfrac{Γ ⊢ lhs : Int ∧ Γ ⊢ rhs : Int}{Γ ⊢ lhs >= rhs : bool}$                                   | Integer greater-or-equal          |
|                             | $\dfrac{Γ ⊢ lhs : bool ∧ Γ ⊢ rhs : bool}{Γ ⊢ lhs >= rhs : bool}$                                 | See [truth tables]                |
| expression == expression    | $\dfrac{Γ ⊢ lhs : Int ∧ Γ ⊢ rhs : Int}{Γ ⊢ lhs == rhs : bool}$                                   | Integer equality                  |
|                             | $\dfrac{Γ ⊢ lhs : bool ∧ Γ ⊢ rhs : bool}{Γ ⊢ lhs == rhs : bool}$                                 | See [truth tables]                |
| expression != expression    | $\dfrac{Γ ⊢ lhs : Int ∧ Γ ⊢ rhs : Int}{Γ ⊢ lhs \text{ != } rhs : bool}$                          | Integer nonequality               |
|                             | $\dfrac{Γ ⊢ lhs : bool ∧ Γ ⊢ rhs : bool}{Γ ⊢ lhs \text{ != } rhs : bool}$                        | See [truth tables]                |
| expression && expression    | $\dfrac{Γ ⊢ lhs : bool ∧ Γ ⊢ rhs : bool}{Γ ⊢ lhs\ \&\&\ rhs : bool}$                             | Short-circuiting AND              |
| expression \|\| expression  | $\dfrac{Γ ⊢ lhs : bool ∧ Γ ⊢ rhs : bool}{Γ ⊢ lhs\ \|\|\ rhs : bool}$                             | Short-circuiting OR               |
| f(e₁, ..., eₙ)              | $\dfrac{f : (T_1, ..., T_n) → R ∧ Γ ⊢ e_i : T_i}{Γ ⊢ f(e_1, ..., e_n) : R}$                      | Function call                     |
| disclose(e)                 | $\dfrac{Γ ⊢ e : T}{Γ ⊢ disclose(e) : T}$                                                         | Converts `e` to public visibility |
| emit E(e₁, ..., eₙ)         | $\dfrac{E : event(T_1, ..., T_n) ∧ Γ ⊢ e_i : T_i}{Γ ⊢ emit\ E(e_1, ..., e_n) : ()}$              | Event emission                    |

In the rules above, $Int$ stands for any single integer type from `{i8, i16, i32, i64, u8, u16, u32, u64}`. Both operands of a binary operator must have the **same** integer type.

### Overflow and underflow

Integer overflow and underflow is checked at runtime and causes a trap (runtime error).

### Floored division and remainder

The remainder always has the sign of the right-hand side.

| a   | b   | a / b | a % b |
| --- | --- | ----- | ----- |
| 3   | 16  | 0     | 3     |
| -3  | 16  | -1    | 13    |
| 3   | -16 | -1    | -13   |
| -3  | -16 | 0     | -3    |

### Truth tables

[truth tables]: #truth-tables

| a         | !a    |
| --------- | ----- |
| **false** | TRUE  |
| **TRUE**  | false |

| a         | b         | a && b | a \|\| b | a == b | a != b | a < b | a &lt;= b | a > b | a >= b |
| --------- | --------- | ------ | -------- | ------ | ------ | ----- | --------- | ----- | ------ |
| **false** | **false** | false  | false    | TRUE   | false  | false | TRUE      | false | TRUE   |
| **false** | **TRUE**  | false  | TRUE     | false  | TRUE   | TRUE  | TRUE      | false | false  |
| **TRUE**  | **false** | false  | TRUE     | false  | TRUE   | false | false     | TRUE  | TRUE   |
| **TRUE**  | **TRUE**  | TRUE   | TRUE     | TRUE   | false  | false | TRUE      | false | TRUE   |

## Utxo methods and coroutine lifetimes

The basic flow for a coordination script interacting with a Utxo resembles:

1. Coordination script starts.
2. It calls a Utxo's `main fn`, which spawns the Utxo and starts its execution.
3. The `main fn` runs until it ends or hits a `yield`.
4. The Utxo makes itself suspendable by storing locals and program counter to globals / linear memory ("stackless").
5. Control flow then returns back to the coordination script caller.
6. The main-fn call expression evaluates to a handle to the new Utxo.
7. The contents of the `yield` determine what methods/ABIs are available:
    - Methods which contain no `resume` statements are "normal"; they can read (and write) storage, but do not affect the Utxo's lifetime.
      - Writing storage mutates the Utxo, which is logically similar to consuming it and producing another Utxo, but it cannot affect the Utxo's liveness or exposed ABIs, so we do not say that its lifetime has changed.
      - In Rust terms, `fn(&self)` and `fn(&mut self)`
    - Methods containing `resume` statements must return unit. The `resume` statement transfers control flow to the current `yield` point and runs until another `yield` point is hit, at which point the caller sees the method as having returned. Such methods therefore affect the Utxo's lifetime.
      - Flow typing by the caller is responsible for tracking the handle used to call the method.
      - In Rust terms, `fn(self) -> Self`, `-> Utxo`, `-> Option<Utxo>`, etc.

Utxo method calls are non-reentrant. Calling a method on a Utxo that
already has an active method invocation traps, even through a different
handle. An invocation remains active while an effect it raised is being
handled.

### Public UTXO methods

A `pub fn` directly inside a `utxo` declares a method exposed at every yield
point in every `main fn` of that UTXO. Public methods are available alongside
the methods from explicitly yielded ABIs:

```starstream
utxo Foo {
    main fn new() {
        yield();
    }

    pub fn value() -> i64 {
        42
    }
}

script fn example() -> i64 {
    Foo::new().value()
}
```

Public methods are callable on concrete `Foo` handles without an ABI cast.
Erasing a handle to `Utxo` loses this static access; downcast it back to `Foo`
to recover access. Public methods do not bypass UTXO lifetime rules.

Their bodies follow the same rules as explicit ABI methods: they may access
storage, and methods using `resume` must return unit. A public `resume` method
can advance execution from any yield point. Public methods cannot themselves
`yield`. Plain `fn` declarations remain private helpers.

A public method's name must not conflict with another function (including
constructors and private helpers) or an ABI implementation method in the same
UTXO. Public methods do not declare a named ABI.
`pub fn` is only permitted directly inside a `utxo` or `token`, not at the top
level or inside an ABI declaration or implementation.
