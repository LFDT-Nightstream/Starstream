# Cross-contract calls

The original multifile fixture declares two contracts.
`main.star` imports `helper` from `other.star` and calls it from the exported `run` script.
The anonymous test calls `run` in `main.star`. [Original entry](../../../../../../starstream-to-wasm/tests/multifile/cross_contract/main.star) · [Original dependency](../../../../../../starstream-to-wasm/tests/multifile/cross_contract/other.star)

KINK compares the return of `run` as `i64(9)` and the anonymous test as unit against the native Wasmtime workspace observer.
The native observer compiles the two contract entries into separate components.
The KRS queries record the call and return through the distinct coordinator for `other.star::helper` from both entry points.

From `semantics/starstream-krs`, with `KRS` set and the native oracle built:

```sh
bun interpret/kink/graph/cross-contract/generate.ts
"$KRS" kink emit --corpus interpret/kink/graph/cross-contract
"$KRS" kink compare --corpus interpret/kink/graph/cross-contract --locked
"$KRS" kink query --corpus interpret/kink/graph/cross-contract --locked
```
