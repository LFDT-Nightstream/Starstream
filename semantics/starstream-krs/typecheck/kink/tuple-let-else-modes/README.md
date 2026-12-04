# Annotated and modified tuple let-else

These sixteen authored controls compare checker admission and diagnostic families with frozen Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.
The annotated forms carry the resolved annotation into the tuple initializer and pattern.
The `mut`, `pub`, and `pub mut` modifiers carry their existing visibility and mutability into the success bindings.
The public initializer check precedes fallback checking.

Positive cases cover both terminal and continuing statements and both irrefutable and refutable patterns.
Negative controls exercise unknown and incompatible annotations, mutation of an immutable binding, and disclosure on a private initializer.
Source shape is checked separately against the native AST. [Parser comparisons](../../../syntax/kink/let-else-blocks/tuple-modes/README.md)

Run from `semantics/starstream-krs` with `KRS` set and `STARSTREAM_MODULE_CHECK_ORACLE` pointing to the frozen native module checker.

```sh
leaf=typecheck/kink/tuple-let-else-modes
"$KRS" kink emit --corpus "$leaf"
bun progress.ts run typecheck "$leaf" compare --locked
bun progress.ts run typecheck "$leaf" query --locked
```
