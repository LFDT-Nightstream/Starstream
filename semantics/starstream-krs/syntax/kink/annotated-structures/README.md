# Annotated named binding patterns

Native Starstream applies the optional local type annotation to every pattern. The syntax term for an annotated structured binding carries its modifiers, pattern, type, initializer and any following body. Named tuple and record patterns enter the same term as anonymous tuple patterns.

The pinned parser is Starstream `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`. The native rule is `starstream-compiler/src/parser/statement.rs::statement`. The unannotated control retains the bytes of `typecheck::tests::refutable_let_pattern_requires_else`, reused from the [variant binding AST cohort](../variant-binding/FLOW.toml).

The paired comparison covers 18 acceptance results and all 12 accepted normalized ASTs. The cases exercise continuing and terminal declarations, empty payloads, qualified and nested patterns, trailing separators, and the four modifier combinations. The six negative sources probe annotation syntax, pattern fields and separators, modifier order and the statement delimiter. The three AST queries cover annotated continuing and terminal bodies and the public mutable form.

The checker still needs to dispatch named typed patterns to their nominal declarations while preserving the annotated initializer type and visibility and mutability flags. Before pattern inference, the pinned native checker evaluates the initializer, resolves and checks the annotation, then checks the public-binding requirement. A refutable named pattern still requires a fallback. The exact unannotated control has E0057 at that later stage. This corpus compares parsing and source ASTs.

Run from `semantics/starstream-krs`. Use `STARSTREAM_NATIVE_AST_ORACLE` to select the pinned parser adapter.

```sh
krs kink compare --package starstream-syntax --definition parse --corpus syntax/kink/annotated-structures --jobs 2 --locked
krs kink query --package starstream-syntax --definition parse --corpus syntax/kink/annotated-structures --locked
```
