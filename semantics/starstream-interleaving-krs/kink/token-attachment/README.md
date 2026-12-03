# Token attachment interleaving

This corpus compares `Attach` and `EnterAttach` at established checkpoints from Starstream revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
The KRS rules resolve handles within the current process, check resource kinds and the live owner relation, and advance the projected replay state.
`Attach` binds ownership when it schedules the callback.
`EnterAttach` checks the token interface and binds the callback's destination handle to that owner.

The native observer runs pinned Quint and projects its ITF states.
It reads each action's arguments from the parsed selector and verifies the shared detached-payment checkpoint prefix.
A disabled action has no successor state.
An enabled action compares the derived owner and resolver maps, process and invocation phase, instance stack, call depth, and effect depth.
The surrounding trace supplies the initial state, the original callback return and result reception, and full call-frame contents. [Pinned action definitions](../../../../starstream-interleaving-spec/spec/starstream.qnt#L743) · [Pinned selectors](../../../../starstream-interleaving-spec/spec/test.qnt#L30)

| Case | Observed transition |
| --- | --- |
| Detached payment | `attach(8, 9)` resolves token `0` and UTXO `0`, assigns the owner, and schedules the token callback |
| Callback entry | `enter_attach(42, 3)` makes token `0` executable and maps callback handle `42` to UTXO `0` |
| Wrong interface | `enter_attach(42, 4)` has no successor |
| Repeated attach | The second `attach(8, 9)` has no successor after the pinned callback and result reception |
| Owned ledger input | `attach(8, 7)` has no successor when the loaded token belongs to UTXO `0` |
| Different destination control | The authored two-holder case resolves destination `9` to UTXO `1`. The loaded token still belongs to UTXO `0`, so `attach(8, 9)` has no successor |

All six required comparisons and six claimed query rows passed locked.
The wrong-interface case killed the interface mutant. All three owned-token cases killed the mutation permitting replacement of a live owner.

The native model has no transition to clear the prior owner before scheduling a new attachment.
The loaded-token transfer remains open at that replay boundary.
Closing it requires a replay detach event and callback entry, a check that the supplied source resolves to the live owner, and agreement about when a successful callback clears ownership.
The same token ID must then resolve through the new attachment before finalization. [Pinned replay event vocabulary](../../../../starstream-interleaving-spec/src/trace.rs#L220)
The existing runtime comparison observes both callbacks, including detach, through its separate guest and native host semantics. [Runtime comparison](../../../starstream-krs/integration/kink/loaded-token-transfer/README.md)

Run from `semantics/starstream-interleaving-krs` with `KRS` configured and Quint 0.32.0 installed under `starstream-interleaving-spec/node_modules/`.
Set `STARSTREAM_REPOSITORY` to the Starstream checkout when running from a scratch package.

```sh
bun kink/token-attachment/observe-native.ts --capture
"$KRS" check --package starstream-interleaving-krs --definition token-attach
"$KRS" kink emit --corpus kink/token-attachment
"$KRS" kink compare --corpus kink/token-attachment --locked --jobs 2
```
