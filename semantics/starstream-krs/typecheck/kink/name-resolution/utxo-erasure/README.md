# UTXO handle erasure

This corpus compares the exact native compiler sources for concrete-to-root upcast acceptance, member access on an erased handle (E0021), distinct concrete types in an argument (E0031), and implicit downcast in an initializer (E0003).
The controls cover concrete public-method dispatch at the type boundary, erasure through an annotation and an inferred alias, and a unit-returning method available through ABI narrowing.
The accepted original includes explicit and tail returns, a call argument, two annotated initializers, and a mutable local assignment.
KRS records an explicit upcast at each concrete-to-root conversion and preserves the declared erased type in the checked local and result. [Runtime corpus](../../../../interpret/kink/graph/utxo-erasure/README.md)

Run from `semantics/starstream-krs` with the native oracle built and `KRS` set.

```sh
bun typecheck/kink/name-resolution/utxo-erasure/generate.ts --check
bun progress.ts run typecheck typecheck/kink/name-resolution/utxo-erasure compare --locked
```
