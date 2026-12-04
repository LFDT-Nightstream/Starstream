# Cross-contract embedded test events and outputs

This comparison runs the original `test1` from `main.star` with `other.star` in the same workspace. Both modules are verified against the original Starstream pin `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`. [Original snapshot](../../../../../../../starstream-to-wasm/tests/snapshots/multifile@cross_contract.snap)

The native `--embedded-test` observer creates the original components, resolves the imported coordinator and selects the test by its export. It reads the scalar application events and created UTXO output list from the actual Wasmtime store.
The KRS observer selects test index 0 on the checked source graph and reads the application event list and UTXO creation trace from the completed guest. The invocation starts without hydrated resources. The observer also checks that each created UTXO has a returned resource view and that the test returns Unit.
The compared counts are zero events and zero UTXO outputs. The [parent corpus](../README.md) retains the Unit result comparison and the ordered coordinator call query.

From `semantics/starstream-krs`, set `STARSTREAM_CROSS_CONTRACT_EMBEDDED_ORACLE` to the pinned executable supporting `--embedded-test` and configure KRS.

```sh
leaf=interpret/kink/graph/cross-contract/embedded-observations
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
```

The locked comparison used the embedded adapter linked against the target pin's compiler, runtime, and Wasm artifacts.
