# Erased UTXO returns and lifecycle

The direct KRS patterns execute the exact accepted native compiler fixture.
Both return paths of `early` return an erased UTXO with handle 0.
`upcasts` returns the erased handle 3 from the reassignment.
Each handle retains the original `Holder` declaration identity. [Original static comparisons](../../../../typecheck/kink/name-resolution/utxo-erasure/README.md)

The paired case appends one embedded test that calls `upcasts` and discards the result.
Each peer runs the same extended source, then projects the output resource lifecycle and method counts.
Both observe four suspended outputs with no methods.
The native direct-export adapter allocates no result slot for the bare resource-returning call, so the handle and return type assertions use KRS execution.

Run from `semantics/starstream-krs` with the native oracle built and `KRS` set.

```sh
bun interpret/kink/graph/utxo-erasure/generate.ts
bun progress.ts run interpret interpret/kink/graph/utxo-erasure compare --locked
bun progress.ts run interpret interpret/kink/graph/utxo-erasure query --verify --locked
```
