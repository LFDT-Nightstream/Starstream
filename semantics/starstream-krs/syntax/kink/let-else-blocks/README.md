# Braced `let … else` fallbacks

The pinned compiler uses the ordinary block parser for a local binding's fallback. This corpus checks that the source term retains the braces around a statement sequence or an empty block, and retains a following expression separately from the fallback.

Starstream reference `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`, `starstream-compiler/src/parser/statement.rs`.
The `parser::statement::tests::let_else_pattern` case reuses the original statement bytes and the wrapper in [the upstream parser corpus](../upstream/FLOW.toml). Neighbor cases vary the pattern, annotation, contents of the fallback, and presence of a following expression. Four malformed neighbors exercise the required braces, annotation and statement delimiter.

The native projection and KRS syntax agree on 14 acceptance results and 10 normalized ASTs. The three AST queries have witnesses for terminal literal binding, an empty fallback followed by another expression, and an empty fallback following a named variant pattern.

The parser accepts an empty fallback. A separate pinned compiler check reports E0058 on all four empty-fallback controls in this leaf. The two terminal literal controls with `return;` typecheck. These checks identify the semantics for the receiving checker and do not constitute a KRS checker comparison in this leaf. The anonymous tuple fallback is included here at the source AST boundary. Binding modifiers and type annotations on structured fallback bindings remain outside this cohort.

Run from `semantics/starstream-krs` with the native AST oracle built against the current projection. To compare against a pinned native adapter, set `STARSTREAM_NATIVE_AST_ORACLE` to its executable.

```sh
krs kink compare --package starstream-syntax --definition parse --corpus syntax/kink/let-else-blocks --jobs 2 --locked
krs kink query --package starstream-syntax --definition parse --corpus syntax/kink/let-else-blocks --locked
```
