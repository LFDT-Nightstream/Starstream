# Annotated and modified tuple let-else syntax

These authored controls compare acceptance and normalized source AST with the native parser at Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.
The annotated cases reuse the ordinary tuple binding mode and keep the type annotation.
Unannotated modified declarations preserve `mut`, `pub` or `pub mut` after `let`.
A plain unannotated tuple continues to use the existing destructuring statement.

Continuing and terminal declarations retain a braced fallback and the correct statement boundary.
A conditional initializer includes its own `else` before the binding fallback.
Ordinary annotated or mutable binding, plain tuple fallback, and three enum fallback forms keep their existing terms.
The malformed cases cover a missing annotation, missing fallback braces, reversed modifiers and a missing terminator.

The public tuple with a private initializer agrees at the source AST boundary.
The frozen native checker rejects that source with `E0045`.
The modifier rules here cover anonymous tuples; scalar and record modifier fallbacks are separate grammar work.
Original selectors remain in the [parent corpus](../FLOW.toml).

Set `STARSTREAM_NATIVE_AST_ORACLE` to the pinned native parser observer.
Run from `semantics/starstream-krs` with KRS configured.

```sh
leaf=syntax/kink/let-else-blocks/tuple-modes
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
```
