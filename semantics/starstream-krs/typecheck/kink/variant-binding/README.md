# Positional variant bindings without else

An ordinary structured binding carries the parsed pattern in `LetDestructure` or `LetDestructureLast`.
Anonymous tuples keep their product binding rules.
A named positional variant checks the initializer and the selected constructor, then requires the pattern to cover its type before checking the continuation.
An identifier or wildcard covers a payload position. When every payload position is covered, one named case covers the entire enum only when it has no other cases.
The checked body uses `MatchVariants` with that single case.

The original `typecheck::tests::refutable_let_pattern_requires_else` now parses and reports E0057 at the checker.
The source AST corpus checks the original structured binding independently. [Source AST corpus](../../../syntax/kink/variant-binding/README.md)
The original anonymous tuple and named variant binding with an else block are regression controls.
The remaining controls cover accepted single-variant and terminal bindings, and distinguish invalid constructor lookup, arity, scrutinee type, and duplicate payload names from the exhaustiveness decision.
The native comparison checks diagnostic families. Rendered messages and missing-pattern examples have separate obligations.

A literal or nested payload needs structural exhaustiveness and remains outside the positional identifier/wildcard binder.
For example, the native compiler reports E0057 for `let Only::Value(true) = wrapped;` on `enum Only { Value(bool) }`.
The ordinary record-pattern checker is a separate dependency.
An invalid scrutinee combined with duplicate payload names reports E0025 before checking the repeated name.
With a valid scrutinee type, the binder reports E0002 for the duplicate.
Both rules agree with the frozen checker across the new positional controls, and all 11 original cases in this leaf replayed locked. [Positional diagnostic order](positional-payload-order/README.md)

Run from `semantics/starstream-krs` with the native oracle built and `KRS` set.

```sh
bun progress.ts run typecheck typecheck/kink/variant-binding compare --locked
"$KRS" kink coverage --corpus typecheck/kink/variant-binding --tier 1 --depth 1
```
