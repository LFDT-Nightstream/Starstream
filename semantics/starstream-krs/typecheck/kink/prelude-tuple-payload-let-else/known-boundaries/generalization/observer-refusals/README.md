# Lexical scheme observer refusal reasons

This leaf exercises the lexical-scheme observer's import, declaration-registration and result-annotation checks through their normal source entry point.
The fixtures select helper `choose`, and the generator checks the exact source bytes before using the syntax package's canonical AST.

`imports.star` uses an unresolved WIT package namespace.
`declaration-registration.star` registers a record with an unresolved field annotation before selecting a valid helper.
`return-type.star` uses an unsupported generic result annotation.
The generic resolution leaves registration unchanged, so the observer reaches its own result-annotation check.

All three claims held in joined locked run `3540fe43-7d1d-45d1-b392-5d87a292b60e`.
The report SHA-256 is `1f8aa078720bc7382d60c9ed48185b7fb5ecf22606ae6ced52400fc1ec03f719`.

These states describe the KRS observer's availability.
The [parent comparison](../README.md) carries the frozen native checker observations.

Run from `semantics/starstream-krs` with the pinned KRS executable.

```sh
leaf=typecheck/kink/prelude-tuple-payload-let-else/known-boundaries/generalization/observer-refusals
bun "$leaf/generate.ts"
"$KRS" kink query --package starstream-typecheck --definition lexical-schemes --corpus "$leaf" --no-explain --locked
```
