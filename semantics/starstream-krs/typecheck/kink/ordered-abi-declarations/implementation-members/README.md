# ABI implementation member signatures

The checked signature comparison exercises ABI-valued implementation parameters and results through the ordinary resource catalog and checked graph.
Its two observers receive the same source and use pinned native Starstream `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a` and the KRS checker.
Accepted witnesses compare named ABI identity, parameter labels and order, result type and checked callable role.
Refused witnesses compare the ordered diagnostic families.
The KRS observer checks the diagnostic owner and requires an empty checked graph on refusal.

| Control | Checked outcome |
| --- | --- |
| Nominal `B` parameter and return | The implementation preserves `B` in both positions. |
| `B` and identically shaped `C` parameters, then a method call on the returned `B` | Both nominal parameter types and the result remain distinct. |
| Parameterless `B` result with a diverging body | The `B` result is admitted. |
| Existing erased `Utxo` implementation and scalar disagreement | Erased `Utxo` is admitted. `bool` substituted for it gives E0031. |
| Unknown implementation formal or result type | E0011 |
| Wrong nominal argument at the call site or in the implementation signature | E0031 |
| Wrong nominal result in the signature or body | E0009 |
| Valid body and implementation formal plus result disagreement | The formal disagreement comes first, E0031. |
| Intrinsic body failure and implementation signature disagreement | The body failure comes first, E0009. |
| Invalid implementation body and a later helper with unsigned negation | E0009 followed by E0005. |

The implementation signatures are resolved in scope with the same formal and result readers used for private resource functions.
Signature registration supplies only resolved methods to the catalog.
Implementation checking retains the body result and the existing ABI conformance sequence.
The comparison covers the checker boundary. Guest dispatch, component ABI encoding and source label spans have separate evidence.

From `semantics/starstream-krs` with the configured KRS executable:

```sh
leaf=typecheck/kink/ordered-abi-declarations/implementation-members
oracle=typecheck/diagnostics-kink/wasm-upstream/checked-signatures
bun typecheck/kink/upstream/checked-facts/build-native.ts "$oracle/native.rs" "$oracle/.native-oracle"
krs kink compare --package starstream-diagnostic-input --definition main --corpus "$leaf"
krs kink compare --package starstream-diagnostic-input --definition main --corpus "$leaf" --locked
```

`STARSTREAM_CHECKED_SIGNATURES_ORACLE` can select a prebuilt native observer for the same pin.
