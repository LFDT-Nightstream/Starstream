# Constructor annotation checks on the module graph

This corpus loads four of the parent corpus's Starstream fixtures into the ordinary graph checker.
It checks an empty constructor, a failed formal type lookup, and two result annotation errors combined with repeated formal names.
The unresolved result must appear in the constructor's signature diagnostics before body checks.
The mutations exercise lexical failure masking the result annotation and signature checking deferring an unresolved result to the body.
[Native diagnostic comparison](../README.md)

Run from `semantics/starstream-krs` with the pinned `KRS` executable configured.

```sh
leaf=typecheck/kink/utxo-constructors/graph
bun "$leaf/generate.ts"
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink query --corpus "$leaf" --full --no-explain --locked
"$KRS" kink run --corpus "$leaf" --locked
"$KRS" kink coverage --corpus "$leaf" --tier 1 --locked
```
