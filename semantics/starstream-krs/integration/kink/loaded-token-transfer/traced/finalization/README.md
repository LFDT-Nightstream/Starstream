# Captured attached-token finalization

This comparison uses the token getter and owner observed in the [distinct-coordinator capture](../README.md). The guest returns, and the captured getter reports interface 0 and storage `[1, 0, 0, 0]`. The test host records token 0 on holder 1 and two UTXO histories have storage reads. The reference adapter verifies the original source bytes and reruns the capture before comparing the typed checkpoint.

The isolated post-guest checkpoint supplies the observed owner and token storage. At this checkpoint, the pinned Quint getter advances the output cursor from 2 to 3. A control replaces the declared output owner with the original holder 0, which leaves the transition disabled. KINK compares the same checkpoints against the sibling KRS `token-getter` definition.

The native capture still returns `MissingStorageRead` during transaction interleaving. The checkpoint supplies the state after the guest and the completed UTXO positions as inputs, so full replay and proof coverage remain open.

With the [native trace observer](../README.md) prepared and the existing Quint dependencies installed, run from `semantics/starstream-interleaving-krs`.

```sh
leaf=../starstream-krs/integration/kink/loaded-token-transfer/traced/finalization
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 1 --locked
```
