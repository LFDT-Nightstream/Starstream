# Ordered UTXO finalization scan

The `utxo-scan` facet starts after the entry coordinator has returned.
Its input carries the transaction phase, whether the call stack is empty, the pending ABI read count, the output cursor, the next UTXO ID, and ordered remaining allocations.
Each allocation supplies its slot ID and its live or consumed lifecycle.
A live slot carries its integer-valued storage checkpoint and ordered registered method names.
Each slot also carries the presence and logical payload of its trailing storage getter.

A live slot's getter must match its checkpoint before the scan records a storage read and each ABI read in registration order.
A consumed slot advances through a skip and requires the getter to be absent.
Each successful slot advances the cursor once, and the supplied allocations must reach the next UTXO ID.
An invalid slot or starting checkpoint disables the scan.
A live slot with no registered methods has its own unsupported result.
The fixture exercises explicit retirement and live slots with callable methods. Native scheduler behavior around a live methodless resource remains open.

The exact original source is `MULTI_UTXO` in `starstream-proving-runtime/tests/common/mod.rs` at `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
The upstream selector is `starstream-proving-runtime/tests/runtime_e2e.rs::multiple_utxos_finalize_in_allocation_order_with_consumed_gap`.
The source bytes have SHA-256 `796affca441a02d76e1fa9e4262763caece5e465776853861a2776ae450b8452`.
The generator checks and executes that source with the canonical interpreter.
It forms allocation IDs from the ordered `Create` events, retains the interpreter's live or retired terminal views, and pulls getter presence and values from the existing integration history feed.
The start fields describe the handoff before the first UTXO scan.

The positive native comparison independently captures the pinned original and reads the allocation-attributed UTXO prefix of its native finalization suffix.
KRS advances to cursor 3 after reading slot 0's count 11 and ordered methods `increment`, `finish`, skipping slot 1, and reading slot 2's count 31 and the same ordered methods.
The cursor is ready for the token region as defined by the existing `token-getter` vocabulary.
Coordinator and transaction completion belong to later phases.

The two negative controls modify the same generated slot and its corresponding scheduler history.
Removing slot 0's getter yields native `MissingStorageRead`.
Adding that getter to consumed slot 1 yields native `UnconsumedSteps`.
The KRS facet disables both scans.
The boundary is a logical projection over decoded storage and ABI names. Physical Wasmtime handle aliases, statement and storage commitments, circuit proofs, and ledger persistence belong to their existing boundaries.

## Replay

Run from `semantics/starstream-interleaving-krs` with the configured KRS.
The corpus requires the published integration history feed and the pinned fixture observer in `../starstream-krs`.
Scratch runs can set `STARSTREAM_KRS_DIR` to the language workspace and reuse its already-built native oracles.

```sh
export STARSTREAM_KRS_DIR="${STARSTREAM_KRS_DIR:-$PWD/../starstream-krs}"
export KRS=/path/to/k-rust/target/debug/krs
export CARGO_NET_OFFLINE=true CARGO_BUILD_JOBS=2
leaf="$PWD/kink/utxo-finalization"

bun "$STARSTREAM_KRS_DIR/interpret/kink/multi-utxo-finalization/build-native.ts"
bun "$leaf/generate.ts"
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --lock "$leaf/kink.lock" --jobs 2 --locked
"$KRS" kink query --corpus "$leaf" --lock "$leaf/kink.lock" --full --locked
```

The locked comparison records three equal results.
The locked full query confirms all three claimed pattern hits and the absence of hits for the other case and pattern pairs.
Both targeted mutations were killed. The consumed-slot control detects a duplicate getter that is silently ignored, and the original positive detects reversed ABI read order.
