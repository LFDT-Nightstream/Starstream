# Empty ABI implementation bodies

Both checkers receive each source unchanged.
The native observer uses Starstream `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
The KRS member reader preserves the existing `BracedBlock` syntax, and the shared body report checks empty bodies through the same missing-tail rule as other callables.

| Control | Result |
| --- | --- |
| Empty body with a nominal ABI result, with and without parameters | E0010, missing return |
| Explicit unit tail with a nominal ABI result | E0009, return type mismatch |
| Empty body with a unit result, with and without an erased resource formal | Admitted with the checked method signature |

The comparison reuses the parent leaf's two checker observers and normalizes the same checked declaration facts and ordered diagnostic families.
Token functions and private and public UTXO methods use the shared body report with their existing callable modes.

From `semantics/starstream-krs`, replay with the pinned native signature observer from the parent leaf:

```sh
leaf=typecheck/kink/ordered-abi-declarations/implementation-members/empty-bodies
krs kink compare --package starstream-diagnostic-input --definition main --corpus "$leaf" --locked
```

The direct checker hill-climb uses the same five sources. It distinguishes missing return, a wrongly typed explicit tail, and an empty unit result. The two mutations treat empty braces as a unit expression or require an explicit return from every empty body.

```sh
hill="$leaf/hill-climb"
bun "$hill/generate.ts"
"$KRS" kink emit --corpus "$hill"
bun progress.ts run typecheck "$hill" query --full --no-explain --locked
bun progress.ts run typecheck "$hill" run --locked --compile-workers 1 --jobs 2
```
