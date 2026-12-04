# Constructor namespace publication

These KINK programs use the same source files as the native namespace comparisons.
The generator verifies every source digest from the pinned fixture provenance and passes the parsed workspace through the graph checker's input encoder.
The patterns check namespace occupancy in both import orders, type retention after publication fails, and the prelude `Result` namespace.

Run from `semantics/starstream-krs` with the pinned KRS executable.

```sh
leaf=typecheck/kink/name-resolution/resource-namespace-collisions/hill-climb
bun "$leaf/generate.ts"
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink query --corpus "$leaf" --no-explain --locked
"$KRS" kink run --corpus "$leaf" --full --jobs 2 --locked
```
