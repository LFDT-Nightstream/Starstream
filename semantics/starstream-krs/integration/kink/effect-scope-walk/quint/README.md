# Pinned Quint replay for the effect scope walk

The pinned [`traced_scope_walks_satisfy_the_quint_specification`](../../../../../../starstream-proving-runtime/tests/effect_stack_walk.rs) calls `QuintVerifier::verify` on the execution trace for the handler source and the compact constructor source.
`replay.ts` checks both corpus source files byte for byte against that pinned selector and stages the pinned Quint specification.
It replays each saved native execution from `new_tx` through `execution_complete`, preserving the 30 and 34 recorded execution actions.
The original native interleaver takes its [execution slice before finalization](../../../../../../starstream-interleaving-spec/src/interleaver.rs#L127).
For these captures the finalization suffix starts with the storage read immediately after the entry return.

Run from the repository root with the pinned Quint dependency installed under `starstream-interleaving-spec`:

```sh
bun semantics/starstream-krs/integration/kink/effect-scope-walk/quint/replay.ts
```

Set `QUINT` to select a different installation of the pinned version.
The printed evidence directory contains the rendered Quint runs, logs and actual ITF states.
The existing [KINK lock](../kink.lock) independently covers ordered runtime handler search on all three source variants.

`saved-traces.json` preserves the execution prefixes of the previously captured native transaction streams and the effect-related events from previously captured KRS observation points and completion histories.
The metadata records the source SHA-256 and the original native and KRS capture digests for provenance.
A run refreshes the Quint result and compares it with the preserved KRS events.
With `KRS` set to the pinned executable, add `--live-guest` to collect the current KRS observations through the same adapter as the KINK comparison.

Both variants advance Quint past frame 1, owned by the first UTXO and registering only `Other`.
The KRS `keep_searching` checkpoints preserve the event prefix; the last active scope in that prefix has the same owner and registration.
The saved KRS observations expose logical scope ownership. The numeric Quint frame ID comes from Quint's ITF trace.
Ordered raise, enter, return and resume actors agree for both effects in each variant.
The entry coordinator handles both effects. `Nested` raises and resumes in the entry coordinator for the handler variant and in the second UTXO for the compact constructor variant.
The standalone negative control removes the first skip from the original handler variant and requires Quint to refuse the next handler entry. It uses the same mutation as the original circuit assertion at the logical transition boundary.

This verifies the standalone Quint execution relation and the overlapping logical actor observations.
Native Wasm constraint satisfaction, circuit acceptance and circuit rejection after removing a trace action remain separate assertions.
