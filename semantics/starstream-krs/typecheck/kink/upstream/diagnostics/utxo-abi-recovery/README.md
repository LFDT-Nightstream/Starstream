# UTXO ABI diagnostic recovery

The required `utxo-abi-ordered-checker-recovery` check compares the ordered type diagnostic families from the pinned native checker and canonical KRS checked graph. Each observer receives the same source bytes. The native observer is shared with the original Wasm fixture checker signatures. An admitted source has an empty diagnostic list and a completed graph.

| Case | Ordered native codes | Observation |
| --- | --- | --- |
| `inputs/utxo_impl_abi_err.star` | E0048, E0048, E0030, E0009 | Unknown implemented method, omitted required method, parameter count mismatch, result mismatch across four UTXOs |
| `inputs/utxo_impl_abi.star` | None | A matching nonempty implementation admits the declaration |
| `first-per-declaration` | E0048, E0009 | The failed UTXO stops at its first failure. The next declaration is checked in source order |
| `empty-marker-implementation` | None | An empty implementation of an event-only ABI can be yielded |

Pinned native registration succeeds on the original invalid fixture. Its body loop records one result per top-level declaration. UTXO member checking and ABI signature comparison each stop at the first failure within that declaration. The native return mismatch highlights the earlier ABI method declaration, so its label position is independent of the diagnostic order.

KRS uses the existing recoverable body rejection path for ABI conformance failures. The rejected module retains the ordered diagnostic list and publishes no checked graph. The exact diagnostic label spans, text and secondary labels remain native snapshot evidence.

From the language workspace, build the shared pinned native observer as described in the Wasm fixture checker signature leaf. Then replay the scoped comparison:

```sh
leaf=typecheck/kink/upstream/diagnostics/utxo-abi-recovery
krs kink compare --package starstream-diagnostic-input --definition main --corpus "$leaf" --locked
```

`STARSTREAM_CHECKED_SIGNATURES_ORACLE` can select the already built pinned observer. The optional `STARSTREAM_SOURCE_MODEL` and `STARSTREAM_CHECKER_MODEL` paths allow replay against frozen scratch definitions.
