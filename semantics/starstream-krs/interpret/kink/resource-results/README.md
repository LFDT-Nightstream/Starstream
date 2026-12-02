# Concrete UTXO results

The checked graph publishes the concrete declaration identity in the result of `create_counter` and in the parameter of `consume_counter`.
The caller binds the returned handle and passes it to the consuming script, whose method reads the storage initialized by the constructor.
This fixture exercises the resource boundary from the upstream hash-preimage example with scalar input and storage. [Fixture](concrete-utxo-result.star) · [Upstream example](../../../../../starstream-to-wasm/tests/inputs/require_hash_preimage.star)

Both observers use the same source bytes.
The native compiler runs the embedded test in Wasmtime.
The KRS observer executes the checked graph passed to KINK.
The peer compares successful termination, whether the allocated resource was dropped, and the active method registrations.
The required check compares the two observers. The individual implementation rows report against the raw runtime cells.
The retained test leaves a suspended resource with the `consume` registration.
The consumed test resumes the same handle and leaves a retired resource with no registrations.
The mismatched input reaches the fixture's explicit `error` on both engines. [KINK flow](FLOW.toml)

Run the scoped corpus from `semantics/starstream-krs` with the configured KRS executable and native oracle.

```sh
bun interpret/kink/resource-results/generate.ts
"$KRS" kink emit --corpus interpret/kink/resource-results
bun progress.ts run interpret interpret/kink/resource-results compare --locked
```
