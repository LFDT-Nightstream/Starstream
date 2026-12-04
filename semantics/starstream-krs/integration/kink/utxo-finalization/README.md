# UTXO finalization replay handoff

This case executes the unmodified `MULTI_UTXO` fixture from
`starstream-proving-runtime/tests/runtime_e2e.rs::multiple_utxos_finalize_in_allocation_order_with_consumed_gap` at `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
It reuses the source provenance and pinned capture from `interpret/kink/multi-utxo-finalization`.
The source SHA-256 is `796affca441a02d76e1fa9e4262763caece5e465776853861a2776ae450b8452`.

The guest adapter feeds the canonical interpreter's ordered instance observations and terminal UTXO checkpoints into the existing native transaction scheduler.
It supplies a separate history per allocated instance.
Constructor entry, registration, receive, method reentry and retirement come from the guest events.
Only an instance with a live terminal checkpoint gets a trailing storage read.
The adapter checks its observed storage writes and final active methods against that checkpoint.
It preserves each caller's resource handle binding and uses the existing logical value encoding.

The scheduler derives the output scan from allocation order and the last generation of registered methods.
Its allocation-indexed process map and statement output rows let the observer attribute the raw steps to logical slots and decode the guest checkpoints.
The pinned native peer independently observes the original compiled program under the upstream tracing harness.
Both legs produce:

| Action | Allocation slot | Observation |
| --- | --- | --- |
| Get storage | 0 | `count = 11` |
| Read ABI | 0 | `increment` |
| Read ABI | 0 | `finish` |
| Skip consumed | 1 | |
| Get storage | 2 | `count = 31` |
| Read ABI | 2 | `increment` |
| Read ABI | 2 | `finish` |
| Finalize coordinator | | Coordinator 0 |
| Finish transaction | | |

The normal entry is `integration/kink/handoffs/interleave.ts::runInterleaver`, which calls `starstream-native-oracle --interleave`.
This leaf invokes it with `verify: false`.
The shared observations compare the logical finalization suffix and the ordered event history for each owner.
The root coordinator has 14 events and each of the three UTXOs has seven.
Each constructor entry agrees with its own allocation request. The coordinator calls slot 2, then slot 0, then slot 1. Each method entry belongs to that allocation and returns Unit.
Slot 1 has a retirement event and no getter. The only getters are the last events of slots 0 and 2, and each binds its own output root.
The original corpus keeps the physical Wasmtime and statement snapshot.
Circuit satisfaction, commitment checks, and ledger persistence remain separate obligations.

## Current model boundary

The hydrated-only integration projection rejects the fixture's fresh allocations.
The token projection requires every created UTXO to have a live checkpoint and treats a UTXO entry as a constructor entry.
It refuses the consumed allocation in this fixture.
The scoped adapter adds the missing fresh UTXO construction, method reentry and retirement handling without changing either existing slice.

In the native process histories, a surviving UTXO supplies one trailing `GetStorage`; the interleaver generates `ReadAbi` and `SkipConsumed` as it iterates the allocation order.
The unannotated raw steps obtain their UTXO identity from the scan cursor.
The native boundary rejects a missing survivor getter with `MissingStorageRead` and an extra consumed getter with `UnconsumedSteps`.
Both were exercised with the same projected histories in scratch controls.

The sibling `starstream-interleaving-krs` has a single `token-getter` facet.
Its checkpoint takes the output cursor and allocation count after the UTXO scan.
An independent UTXO scan facet can start from the successful execution checkpoint with explicit allocation slots, each slot's live or consumed lifecycle, the final ordered registrations and the declared logical output rows.
It should own the cursor, next output row and pending ABI ordinal.
`GetUtxoStorage(slot, value)` advances a live slot after matching its output row and opens its ABI enumeration.
`ReadUtxoAbi(slot, method)` consumes the next registration and declared method for that slot.
`SkipConsumedUtxo(slot)` advances a consumed slot after any previous ABI enumeration is complete.
Completion hands the cursor to the existing token getter.
The guest can supply its existing ordered events and checkpoints. The verifier owns step enablement and scan order.
Use an explicit lifecycle tag in a typed handoff. The native scheduler's empty-registration convention is a translation detail that still needs evidence for a possible live UTXO with no methods.

## Replay

Run from `semantics/starstream-krs` with its configured KRS and the existing debug native oracle.
The pinned native fixture observer is built by the original corpus.
It may reuse a known pinned archive via `STARSTREAM_PINNED_REPO`.

```sh
export STARSTREAM_KRS_DIR="$PWD"
export KRS=/path/to/k-rust/target/debug/krs
export CARGO_NET_OFFLINE=true CARGO_BUILD_JOBS=2
leaf="$PWD/integration/kink/utxo-finalization"
bun interpret/kink/multi-utxo-finalization/build-native.ts
bun "$leaf/generate.ts"
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --lock "$leaf/kink.lock" --jobs 2 --locked
```

The locked replay uses native observers built once for both finalization corpora and regenerates the checked fixture from the pinned source.
