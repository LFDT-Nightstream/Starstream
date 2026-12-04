# Underscore-digit bindings in handler patterns

The language specification defines `identifier ::= [a-zA-Z_][a-zA-Z0-9_]*`.
A bare `_` denotes a wildcard and a pattern can also be a scoped name.
[Language identifier grammar](../../../../../../docs/language-spec.md#grammar) · [Native pattern grammar](../../../../../../starstream-compiler/src/parser/pattern.rs)

At Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`, the native wildcard alternative consumes `_` when the next character cannot start an identifier.
Its `just('_').then_ignore(text::ident().not())` guard accepts the prefix of `_0` and leaves the digit unconsumed.
The frozen native observer reports `found '0' expected ',', or ')'` in a nested tuple payload and `found '0' expected ',', or '}'` in an explicit record field pattern.
KRS represents `_0` as a whole identifier in both positions, and the KINK patterns assert the exact binding token in each normalized AST.
The acceptance difference is report-only, and the refusal snapshot records the native diagnostic.

The same native parser accepts bare `_`, `_name`, qualified `pkg::_0`, record-field shorthand `_0`, and a function declaration named `_0`.
Those five controls compare admission and normalized AST.

Run from `semantics/starstream-krs` with `STARSTREAM_NATIVE_AST_ORACLE` set to the frozen observer recorded in [PROVENANCE.toml](PROVENANCE.toml).

```sh
leaf=syntax/kink/abis-effects/underscore-digit-pattern
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink accept --corpus "$leaf" --projection native-pattern-refusal
"$KRS" kink compare --corpus "$leaf" --jobs 2
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
"$KRS" kink query --corpus "$leaf" --full
"$KRS" kink query --corpus "$leaf" --full --locked
```
