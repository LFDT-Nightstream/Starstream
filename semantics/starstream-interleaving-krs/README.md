# Starstream interleaving checkpoints

## Process scheduling and action replay

Process scheduling consumes an ordered list of local event traces, with the entry process first and additional processes assigned in instantiation order.
Each process has a local cursor. The scheduler switches the active cursor at calls, returns, and effect routing. It synthesizes begin, skipped handler, preload, and output finalization actions from the relevant inputs and checkpoints.
Its result is a merged execution prefix, a transaction trace and statement with process allocation lists, or the first native scheduling error.
The replay configurations consume linear actions and validate invocation, resource and effect transitions against the statement. [Comparison boundaries](../starstream-krs/docs/architecture.html#flow-process-scheduling)

The `transaction-scheduler` definition keeps pending constructors and handle bindings per caller, outstanding attachment destinations per token, allocation lists, and live UTXO method registrations.
Loaded methods and token owners come from the ledger input. A preload precedes root-entry validation, and the execution prefix includes it. A pending constructor error takes precedence over a missing next process when the native effect condition applies.
After root return, the scheduler checks for an unassigned process, counts declared token owners, and validates coordinator tails in allocation order. It then checks and emits UTXO and token output actions before appending coordinator finalizers and the finish action.
The statement keeps output slots in allocation order, including gaps for consumed UTXO slots. [Native scheduler](../../starstream-interleaving-spec/src/interleaver.rs) · [Canonical scheduler corpus](kink/transaction-scheduler/FLOW.toml) · [Effect trace corpus](kink/effect-trace/FLOW.toml)
Execution-only requests check the remaining local cursors after root return and publish the merged execution. Full transaction requests also run the output phases. Locked comparisons cover 86 native scheduler cases. Seven additional KRS probes inject malformed resource arguments outside the native `u8` and `[u32; 4]` types. Both entrypoints validate those widths before scheduling. A representable reserved kind still fails when its lane is processed. [Lock](kink/transaction-scheduler/kink.lock)

## Transaction commitment

The `transaction-commitment` definition consumes the verifier's statement and packed root map.
It checks owner allocation ranges, token references, and field words before encoding ordered records as eight-word blocks with zero padding.
The native comparator checks acceptance and runs the KRS encoder on each accepted input.
It passes the exact eight-word blocks to the native oracle's `--fold` mode and requires equality with the verifier's digest before returning success.
The fold primitive is shared. Exact block patterns separately check record framing.
Build the observer with `cargo build -p starstream-interleaving-oracle` from the repository root and set `KRS` to the configured executable.
[Canonical corpus](kink/transaction-commitment/FLOW.toml) · [Patterns](kink/transaction-commitment/PATTERNS.toml) · [Mutations](kink/transaction-commitment/MUTATIONS.toml) · [Lock](kink/transaction-commitment/kink.lock)

## UTXO output scan

The `utxo-scan` definition starts with allocation-ordered lifecycle and storage checkpoints after guest execution.
It checks trailing UTXO getters, records storage and ordered ABI reads for live slots, skips consumed slots, and advances the output cursor to the token region.
The input retains logical storage values and ABI names. [Canonical corpus](kink/utxo-scan/FLOW.toml)

The `utxo-output-action` definition applies one attempted storage getter, ABI read or consumed-slot skip at an observed checkpoint.
It compares the actual attempted action against its declared output, the ordered ABI bindings and the current cursors. [Canonical corpus](kink/utxo-output-action/FLOW.toml)

A live output must have at least one registered method (D23).
During construction or immediately after `YieldBegin` a live slot may temporarily have zero registrations.
A caller cannot finalize then because the stack still contains the invocation.
On return the empty enabled set marks the slot consumed. A loaded input must already have a method before execution begins.
This corresponds to [Quint's completed_lifecycle_matches_abi_count](../../starstream-interleaving-spec/spec/starstream.qnt).
The [methodless live control](kink/utxo-output-action/cases/injected-methodless-live.toml) injects an inconsistent checkpoint into KRS and has no frozen Quint peer.

## Transaction execution checkpoints

The `transaction-execution` definition models entry, resolved UTXO method dispatch, return, and signer assertion at a running checkpoint.
It retains the projected call frames, resolver, lifecycle, and effect scope state.
A single step returns its changed fields alongside the successor checkpoint.
The `Replay` request applies a list of those steps with no intervening checkpoint inputs.
An allocation creates an ordered ABI list for the new slot. Repeated registrations append to that list and add only one entry to the enabled set.
Entering a call consumes the previous resource vector and the next entry starts from empty lanes unless another call supplies them.
The result is `Replayed` with the complete projected state or `Stopped` with the zero-based index of the first disabled step.
A successful prefix can still have frames. Append `Complete` to require an empty stack and a current coordinator in the running phase.

[replay.ts](replay.ts) loads UTXO storage and preloads through `transaction-loading` and supplies its ordered methods to execution.
It appends `Complete` before returning the output boundary.
An entry word must be canonical for the replay modulus 18446744069414584321 before conversion to the centered representative used by Quint.
The commitment transcript accepts unsigned words below 18446744073709551557. Comparisons across both phases retain the original unsigned word and require membership in both domains.
Malformed input and unsupported events raise adapter errors.
Build the oracle as above and run `bun test replay.test.ts` with pinned KRS and Quint to compare a forward-and-consume history and two disabled entries against live Quint.

The canonical corpus compares completion and signer assertions against frozen Quint. Its other execution cases use KRS expectations and mutations. [Canonical corpus](kink/transaction-execution/FLOW.toml) · [Lock](kink/transaction-execution/kink.lock)

## Transaction finalization

The `transaction-finalization` definition uses the interleaved checkpoint to replay coordinator enumeration, the finish action, and the final transaction validity check.
It checks the allocation and output cursors, outstanding ABI reads, declared output count, and the ordered preload lists for each input.
KINK compares all three actions against pinned Quint inputs and results. The terminal check distinguishes input owner slots from declared output UTXO IDs and validates token storage field words. [Canonical corpus](kink/transaction-finalization/FLOW.toml)

## Token attachment

The `token-attach` definition models scheduling and callback entry at a process replay checkpoint.
It resolves both handles in the current coordinator, binds ownership, and verifies the callback interface and destination alias against pinned Quint. [Canonical corpus](kink/token-attach/FLOW.toml)

## Token input loading & output tail

The `token-loading` definition checks the entry coordinator's handle namespace and the storage of a declared input token, binding the next token slot to its handle, interface, and owner. [Token loading corpus](kink/token-loading/FLOW.toml) · [Token output tail corpus](kink/token-output-tail/FLOW.toml) · [Transaction loading corpus](kink/transaction-loading/FLOW.toml)

## Token storage getter

The `token-getter` definition models the interleaving verifier's `get_token_storage` step.
It starts at an already established replay checkpoint and reads the token output declarations from the transaction statement.
The verifier owns the output cursor, ABI read count, token interface table, and live ownership relation.
Loading and attaching tokens occur earlier in replay and produce the checkpoint that this step consumes. [Native replay model](../../starstream-interleaving-spec/spec/starstream.qnt)

The getter requires a running transaction with an empty call stack and no pending ABI reads.
It subtracts the UTXO allocation count from the output cursor to select a token output.
The selected token must exist and its declared output must agree with the presented interface, storage, and live owner.
`Advanced` records the successor cursor. `Disabled` records that the action has no successor.
All other verifier state is preserved by an enabled getter.
The package covers this replay step. Guest execution, ledger persistence, and circuit proofs use their own models.

### Native comparison

The five cases use the pinned `test_token_getter_*` Quint selectors at Starstream revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
They begin after the UTXO storage and ABI scan.
Each negative changes one part of this checkpoint or getter input. The cases cover a missing live owner, a wrong declared owner, a wrong presented interface, and mismatched storage.
The native observer checks the shared checkpoint prefix, the positive cursor change, and the absence of a successor for each disabled getter through the ITF traces.
Seven guard controls also run against Quint.
Four additional KRS checkpoints isolate a nonempty stack, an outstanding ABI read, two UTXO slots and a second token.
The getter arguments come from Quint's parsed test definitions. [Quint selectors](../../starstream-interleaving-spec/spec/test.qnt#L75) · [Canonical corpus](kink/token-getter/FLOW.toml) · [Mutations](kink/token-getter/MUTATIONS.toml) · [Lock](kink/token-getter/kink.lock)

Run all 12 canonical corpora from `semantics/starstream-interleaving-krs/` using the configured KRS executable:

```sh
for corpus in \
  kink/effect-trace \
  kink/token-attach \
  kink/token-getter \
  kink/token-loading \
  kink/token-output-tail \
  kink/transaction-commitment \
  kink/transaction-execution \
  kink/transaction-finalization \
  kink/transaction-loading \
  kink/transaction-scheduler \
  kink/utxo-output-action \
  kink/utxo-scan; do
  "$KRS" kink emit --corpus "$corpus" --check
  "$KRS" kink run --corpus "$corpus" --baselines-only
  "$KRS" kink check --corpus "$corpus"
done
```
