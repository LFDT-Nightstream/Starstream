# Structured binding source AST

This corpus compares full parser artifacts for five structured local bindings.
The exact compiler source for `refutable_let_pattern_requires_else` carries a named tuple pattern in `LetDestructure`.
Native Starstream accepts the source at parsing and reports E0057 at checking. [Checker corpus](../../../typecheck/kink/variant-binding/README.md)

Controls cover an anonymous tuple, a terminal named tuple pattern, a record pattern, and the exact named binding with an else block from `let_else_pattern`.
The first three controls use the shared structured binding productions.
The binding with a fallback retains its existing AST form.

Run from `semantics/starstream-krs`.

```sh
cargo build --locked -p starstream-krs --bin starstream-native-oracle --features native-oracle
bun progress.ts run syntax syntax/kink/variant-binding compare --locked
```
