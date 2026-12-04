# ABI comments and nested handler patterns

The 19 authored inputs compare the pinned native and KRS parser boundary.
Seven admitted sources compare the full normalized AST.
They cover ABI comments at member boundaries, a signature with public and private formals, and nested named tuple, anonymous tuple and record patterns.
Twelve malformed neighbors check nested punctuation, singleton anonymous tuples, missing fields, incomplete qualification and invalid binder syntax.

At Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`, the ABI parser collects comments between members and before the closing brace.
The effect signature and handler pattern parsers use whitespace padding at individual tokens.
Comment placements in those productions and spaced unit patterns remain separate parity observations.
[Native ABI grammar](../../../../../../starstream-compiler/src/parser/definition/abi.rs) · [Native pattern grammar](../../../../../../starstream-compiler/src/parser/pattern.rs)

Run from `semantics/starstream-krs` with `STARSTREAM_NATIVE_AST_ORACLE` set to the frozen observer recorded in [PROVENANCE.toml](PROVENANCE.toml).

```sh
leaf=syntax/kink/abis-effects/nested-boundaries
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 2
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
```
