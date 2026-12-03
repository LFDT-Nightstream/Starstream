# UTXO allocation with a consumed middle slot

This leaf uses the exact `MULTI_UTXO` source and the `example()` invocation of
`starstream-proving-runtime/tests/runtime_e2e.rs::multiple_utxos_finalize_in_allocation_order_with_consumed_gap`,
pinned to `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`. The source is extracted
from the pinned Git blob for `starstream-proving-runtime/tests/common/mod.rs`
with its original whitespace. Its SHA-256 is
`796affca441a02d76e1fa9e4262763caece5e465776853861a2776ae450b8452`.
The KRS case uses the graph checked from those bytes. The native harness confirms
the same bytes against its compiled-in fixture.

The peer assigns each observed handle an ordinal in creation order. On both sides
`CounterUtxo::new` receives counts 10, 20 and 30 at slots 0, 1 and 2. Calls
then reach slot 2's `increment`, slot 0's `increment`, and slot 1's `finish`.
Slot 1 is consumed. Survivors 0 and 2 retain counts 11 and 31 with active
methods `increment` and `finish` in that order. The native lane derives the
survivors from its statement and decoded Wasmtime records. The guest derives
them from chronological `Create` and `Retire` events joined to keyed terminal
checkpoints. The owned KINK pattern checks these guest lifecycle facts directly.

The native snapshot records the complete statement, decoded getter records, and
the finalization sequence: read storage and two ABI entries for slot 0, skip
slot 1, read storage and two ABI entries for slot 2, finalize the coordinator,
and finish the transaction. The adapter also confirms the full original native
pre-finalization trace, constructor identity and boundaries, distinct survivor
storage roots, and absence of a getter for the consumed slot.

The guest result exposes the allocation trace and terminal checkpoints. Its
trace has no post-return scan that ties each allocation ID to an ordered
finalized storage/ABI read or consumed skip. The physical finalization sequence
and statement remain native observations. Circuit satisfaction, commitment
verification and ledger persistence remain separate obligations. The native
capture runs the pinned tracing harness without calling the original
`verify_transaction_sat` assertion.

Both targeted mutations were killed by the original case. The retirement event and the terminal view independently distinguish the two mutants. Tier 1 recorded 392 covered obligations of 2,076 in this single-fixture scope and no data findings.

## Replay

Run from `semantics/starstream-krs` with the project KRS configured.
The builder can reuse a pinned source archive selected by
`STARSTREAM_PINNED_REPO` and the warmed native-ledger target. Otherwise it
extracts the pinned commit. Set `STARSTREAM_MULTI_UTXO_ORACLE` to reuse a
previously built executable.

```sh
export STARSTREAM_KRS_DIR="$PWD"
export KRS=/path/to/k-rust/target/debug/krs
export CARGO_NET_OFFLINE=true CARGO_BUILD_JOBS=2
leaf="$PWD/interpret/kink/multi-utxo-finalization"

bun "$leaf/build-native.ts"
bun "$leaf/generate.ts"
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --lock "$leaf/kink.lock" --jobs 2 --locked
"$KRS" kink query --corpus "$leaf" --lock "$leaf/kink.lock" --locked
```
