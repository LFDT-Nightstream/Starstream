# ABI conformance labels

The original `utxo_impl_abi_err.star` is checked on both paths using the bytes from Starstream `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
The comparison observes the ordered checker diagnostic families, the four primary labels, and both counts and the related declaration label for the arity mismatch.
The native peer reads the structured compiler diagnostics.
The KRS peer uses the method occurrence's location and the ABI declaration identity selected by conformance checking.
The declared method's range comes from the typed parser's declaration sidecar. [Original input](../../../../../../starstream-to-wasm/tests/inputs/utxo_impl_abi_err.star) · [Comparison](kink.lock)

The original arity mismatch compares the implementation's `hello` at `[176, 181)` with the declared `hello` at `[19, 24)`.
The unexpected method points to `goodbye` at `[73, 80)` and the missing method points to the `MyAbi` implementation operand at `[120, 125)`.
The return mismatch points to the declared `hello` at `[19, 24)`.
The control checks a second implemented method and two ABI declarations with the same method spelling.
Its related label selects the method in `Target`, and the primary label selects the corresponding implementation method.

Build the pinned provenance parser and native diagnostic observer as described in [source-comparison](../source-comparison/README.md).
From `semantics/starstream-krs` and using those same observer environment variables, replay the comparison:

```sh
leaf=typecheck/kink/source-origins/abi-conformance
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
```
