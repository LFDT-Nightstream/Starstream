# Annotated public local bindings

The parser preserves the annotation, public and mutable modifiers, and any following body for `let pub` and `let pub mut`.
Four locked AST comparisons cover both forms with and without a following statement or tail.
Six locked admission comparisons cover those forms and reject a missing annotation type and missing initializer.

The AST observer uses the native parser at `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a` with the shared [AST projection](../native-ast.rs).
The checker consumes the same AST forms and checks visibility and assignment. [Checker corpus](../../../typecheck/kink/upstream/diagnostics/public-disclosure-order/README.md)

From `semantics/starstream-krs`, set `STARSTREAM_NATIVE_AST_ORACLE` to the pinned parser observer and replay the focused corpus.

```sh
leaf=syntax/kink/public-locals
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --locked --jobs 2
```
