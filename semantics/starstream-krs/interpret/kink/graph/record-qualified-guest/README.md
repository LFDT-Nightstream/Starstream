# Qualified record guest

The exact two-file workspace constructs a namespace-qualified record, uses a named import alias, and passes compatible record shapes through helpers.
The embedded test checks the computed value in source and traps if it fails.
The projected observation is successful completion of the selected test and its empty UTXO output list.
The scalar assertion is exercised inside the test and is not a returned output.

The frozen native observer selects component export `test5` and verifies the test label through Wasmtime.
KRS selects the test by its checked declaration and verifies that the guest entered that test, returned Unit and allocated no UTXOs.
The corpus contains no record match arms.
The [declaration origin corpus](../../../../typecheck/kink/name-resolution/record-declaration-origin/README.md) observes checker state separately.

From `semantics/starstream-krs`, set `STARSTREAM_EMBEDDED_OUTPUTS_NATIVE` to the pinned observer directory documented in the [embedded output corpus](../exports/embedded-output-context-completion-target/README.md).
Run the single scoped comparison and then replay its lock.

```sh
leaf=interpret/kink/graph/record-qualified-guest
"$KRS" kink compare --corpus "$leaf" --jobs 1
"$KRS" kink compare --corpus "$leaf" --jobs 1 --locked
```
