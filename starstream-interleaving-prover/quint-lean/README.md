# Quint on the circuit's Lean 4.36 toolchain

This experiment checks all 35 selectors in the Rust circuit export against
the imported Quint specification. Each non-padding row takes one Quint step.
Padding preserves the entire carried state and memory and takes no Quint step.
Install the Quint CLI pinned
by the specification and run the check from the repository root:

```sh
npm ci --prefix starstream-interleaving-spec
starstream-interleaving-prover/quint-lean/check.sh
```

The circuit exporter writes [verifier fixtures](../src/batch/lean/verifier_fixtures.rs)
to `StarstreamCircuit/VerifierFixtures.lean`.
[VerifierFixtures.lean](VerifierFixtures.lean) checks `ValidStatement` against Rust's
acceptance of each case and compares all 27 guest `EventKind` block layouts
(`GuestEvent.blocks`) against `starstream_interleaving_spec::events::encode`.
For accepted statements it compares the ordered,
padded blocks before compression and the Quint statement rendered by Rust.
Cases include empty and fully consumed transactions, all nine record kinds,
duplicate ABI methods, entry slots, token owners and malformed statements.
These examples detect drift within the tested cases. They cover canonical
field words and contiguous root ranges, as required by the Lean types.

Quint's Lean embedding and its dependencies target Lean 4.35, while the circuit
is on 4.36. [lakefile.toml](lakefile.toml) bridges that with pins, and nothing
is patched locally:

- Quint is a git dependency at the revision matching the CLI. Lake builds it
  with this project's toolchain and manifest.
- Veil comes from a fork holding the commit Quint's embedding was written
  against plus the Lean 4.36 changes of
  [verse-lab/veil#249](https://github.com/verse-lab/veil/pull/249). Drop the
  fork once Quint moves to a Veil release that includes them.
- lean-auto, Lentil and Lasso are pinned to upstream revisions that build on
  4.36, because that Veil commit still asks for older ones.
- ProofWidgets, aesop, batteries and Qq are pinned to the revisions the
  circuit's Mathlib uses. After a Nightstream bump changes them, the script
  fails and names the packages to update in `lakefile.toml`; then run
  `lake update`.

The script runs the ordinary circuit check, which regenerates the export. It
then compiles the Quint wrapper to `lean_bridge.json` and rechecks the theorem
against it. Packages are built in the circuit's shared package directory, so
all worktrees reuse them.

## Reviewing in VS Code

After running the check once, open [TraceRefinement.lean](TraceRefinement.lean).
This directory is a Lake project using the circuit's Lean toolchain. The
editor reads the generated Quint module from `lean_bridge.json`, so it can show
the theorem and proof goals without Quint on PATH. Rerun the check after editing the Quint sources or Rust circuit.
If the file was open during setup, run **Lean 4: Restart File**.

## What to review

The public theorems are in [TraceRefinement.lean](TraceRefinement.lean):
`traceRefinement`, `segmentRefinement`, `initialRepresented`,
`transactionRefinement`, `verifiedTransactionRefinement`, `coroutineTraceAgreement`,
`branchRecordsEvent`,
`wellFormedPreserved`, `wellFormedInitial`, `wellFormedReachable` and
`witnessConsistent`. Their statements are built from the definitions in
[Statement.lean](TraceRefinement/Statement.lean), which contains no proofs:
`Represents`, `MatchingStep`, `eventSystem`, `eventRows`, `traceEvents`,
`initialCarried`, `zeroMemory`, `initialMemory`, `initialTransaction`
(building on `withSignerROM`, `withMethodROM` and `withTokenOwners` in
`Bridge/`), the IO commitment definitions re-exported from
[IoRows.lean](TraceRefinement/Circuit/IoRows.lean) and
[IoCommitment.lean](TraceRefinement/Bridge/IoCommitment.lean) (`ImplementsCompression`,
`foldCalls`, `FoldBreak`, `IoHashBreak`, `VerifierStatement`, `VerifierRoots`,
`ValidStatement`, `statementRecords`, `transactionCommitment`,
`toQuintStatement` and `TransactionComplete`), and the per-coroutine guest-event
commitment definitions re-exported from
[GuestEventRows.lean](TraceRefinement/Circuit/GuestEventRows.lean) and
[TraceCommitments.lean](TraceRefinement/Bridge/TraceCommitments.lean) (`GuestEvent`,
`opGuestEvent`, `opEventOwner`, `rowGuestEntry`, `rowGuestEvent`,
`guestEventBlocks`, `guestCommitment`, `coroutineEvents`, `coroutineBlocks`,
`coroutineCommitment`, `RootsMatch` and `RootsComplete`).
`Represents` in turn refers to `DispatchContext`, `CallFrames`, `Resources`, `MethodCounts`, `AbiMethods`,
`MethodMembership`, `Tokens` and `Preloaded`,
which are defined next to their lemmas in `Bridge/`.
[Invariant.lean](TraceRefinement/Spec/Invariant.lean) defines `Fresh`, the
states a run starts in, and `Reachable`, the states it gets to. Its
`WellFormed` collects `ArenaLinks`,
`LocalScopes`, `TokenIdle`, `SavedFrames`, `Enabled`, `Instances`,
`ContextIdle`, `MethodTargets`, `MethodLifecycle`, `Invocations`, `PendingAttachment`, `ResourceTypes`, `AbiState`, `OutputInvariant` and `Anchored` from `Spec/`.

The rest is internal and sits under `TraceRefinement/`:

| Directory | Contents |
| --- | --- |
| `Circuit/` | Facts about exported rows, memory ports and replay. No Quint. |
| `Spec/` | The imported Quint module, its step lemmas, and the arena and call-stack invariants. No circuit. |
| `Bridge/` | Relations between circuit memory and Quint state: operands, dictionary, scope tables, call frames, signer preload. |
| `Proof/` | The per-opcode simulation proofs and the induction over rows, in namespace `TraceRefinement.Proof`. |

- `traceRefinement` takes an accepted circuit run, an abstract starting state
  represented by its input columns and initial memory, a signer preload
  predicate on that memory and `ValidTransactionIds` for the rows. The theorem
  constructs one Quint step per row in `eventRows`, which removes only
  `Padding` and preserves order. It proves that the output columns
  and final memory represent the final abstract state. The signer preload
  predicate also holds at the end.
- `segmentRefinement` applies the same theorem to a nonempty contiguous
  segment. Memory replay supplies its two memory boundaries. The prefix and
  suffix can contain arbitrary opcodes. Only entry and token output rows in the segment
  impose obligations under `ValidTransactionIds`. The starting abstract state must
  represent the segment's entry boundary and be well formed. Both theorems
  return `WellFormed` of the final state, so adjacent segments compose.
- `initialRepresented` proves `Fresh`, `Preloaded` and `Represents` for the
  verifier's initial transaction boundary: `initialCarried` (the exported
  `initial_state` of `src/batch/proving.rs`) and `initialMemory`
  (mirroring `transaction_preload` on top of Nebula's zero-initialized ROM and
  RAM images in `src/memory.rs`) against `initialTransaction`. It requires that
  the method dictionary length fits in the field (`methods.length < v1Modulus`)
  and that the method hashes are distinct (`methods.Nodup`), which follows from
  the strictly sorted dictionary the Rust verifier requires.
  `decodeMethod_injective` carries this over to the decoded identities.
- `transactionRefinement` combines `initialRepresented`, `wellFormedInitial`
  and `traceRefinement` into a whole-transaction theorem starting from
  `initialCarried`, `initialMemory` and `initialTransaction`. The caller
  supplies no `Represents`, `WellFormed` or `Preloaded` hypotheses, only the
  dictionary bounds/uniqueness and `ValidTransactionIds`. It also proves that if
  the final carried phase is `Finished`, the reached Quint state is `Finished`.
  `initialCarried` is the exported `initial_state(&[])` with the dictionary
  length substituted in its column. The Rust test
  `initial_state_depends_only_on_dictionary_length` checks on sample
  dictionaries that no other column depends on the dictionary. `initialMemory`
  is still a hand-written mirror of Rust, so keeping it in sync with the Nebula
  preload is part of the audit surface.
- `verifiedTransactionRefinement` binds the whole-transaction run to the
  verifier's IO commitment (`ioDigest output = transactionCommitment compress stmt roots`),
  parameterized over a 12-to-4 block compression function `compress` via the
  per-row `ImplementsCompression compress w` hypothesis on the three shared Poseidon slots.
  Rust emits the permutation constraints for each slot. Lean assumes agreement
  with `compress` on the inputs used in this run. Two functions that agree on
  those inputs satisfy the same slot equations. The separate `committed`
  hypothesis uses the same function to fold the verifier’s records.
  [IoRows.lean](TraceRefinement/Circuit/IoRows.lean) proves how
  the exported rows assemble the tagged blocks, connect the slots and carry
  the digest across all 35 selectors. Thus `runIoChain` derives the final
  digest by folding `compress` over the trace's IO blocks in order.
  [IoCommitment.lean](TraceRefinement/Bridge/IoCommitment.lean) proves sponge
  collision unrolling and tag-framed record injectivity. Unless
  `IoHashBreak compress rows stmt roots` holds (an explicit compression
  collision or zero-IV preimage among the queries actually evaluated when
  folding the trace's IO records and `transactionCommitment`),
  the emitted record stream equals `statementRecords stmt roots`.
  Given this equality and the run and statement conditions,
  [TransactionIds.lean](TraceRefinement/Proof/TransactionIds.lean) derives
  `ValidTransactionIds`. [IoTracking.lean](TraceRefinement/Proof/IoTracking.lean)
  tracks the Quint fields across the run, and
  [refinementOfRecords](TraceRefinement/Proof/IoCommitment.lean)
  proves that the reached Quint state satisfies `observed_transaction t.state = some (toQuintStatement stmt)`
  and `TransactionComplete t`. In addition,
  [GuestEventRows.lean](TraceRefinement/Circuit/GuestEventRows.lean),
  [TraceCommitmentMemory.lean](TraceRefinement/Circuit/TraceCommitmentMemory.lean)
  and [Proof/TraceCommitments.lean](TraceRefinement/Proof/TraceCommitments.lean)
  replay the three 32-bit limb-packed per-coroutine trace commitment RAMs
  (`COL_IN`/`COL_OUT`) from `zeroMemory` through finalization and establish
  `RootsMatch compress rows roots`: every UTXO, token and coordinator root in
  `roots` equals `coroutineCommitment compress rows c` for that coroutine's
  projected `GuestEvent` subtrace. `RootsComplete roots t` equates the UTXO and
  token root counts with their final allocation counters, including consumed
  UTXOs. The coordinator scan starts at one, advances once per coordinator
  record and ends at `next_coordinator_id`, so the roots cover exactly
  `Coord(1)` through `Coord(next_coordinator_id - 1)`.
  `coroutineTraceAgreement` (from
  [Bridge/TraceCommitments.lean](TraceRefinement/Bridge/TraceCommitments.lean))
  proves tag-framed `GuestEvent` injectivity so any external guest VM trace
  committing to the same root agrees with `coroutineEvents rows c` unless
  `FoldBreak` holds. Keeping `transactionCommitment` and
  `ValidStatement` in sync with Rust's `transaction_commitment` and deriving
  `ImplementsCompression` from the permutation constraints remain separate work.
- `wellFormedPreserved` proves that every step of the imported Quint system
  keeps the state well formed. It mentions no circuit. The bridge imports
  the machine actions, including loading, `begin_execution`,
  the calls and their entries, method registration, resource handles and
  finalization. `wellFormedInitial` proves it for a fresh transaction, which
  is `new_tx` or `new_transaction` with any input token owners and signers,
  before any event.
  `wellFormedReachable` combines the two: every state the specification
  reaches is well formed. Its `Reachable` is the imported
  module's reachable set, which contains Quint's and can be larger, because
  the import returns a default where a Quint operation is undefined. That is
  enough for an invariant, and it is not evidence that a state is reachable
  in Quint. So the `WellFormed` hypothesis of the
  refinement theorems holds for any state of a specification run. What a
  segment's entry still assumes is `Represents`: that the abstract state is
  the one the circuit's boundary encodes.
- `eventSystem` uses the imported Quint `Event` type for its labels. The
  [Quint bridge](lean_bridge.qnt) defines `take(event)`, which dispatches to the
  opcode action and records its input in `last_event`. The closed `step` chooses
  from `traceEvents`, the set of events decoded from the active selectors and
  operands of the whole segment. `MatchingStep` checks the label's opcode
  and operands against the circuit row. `branchRecordsEvent` proves that every
  branch of `take` leaves in `last_event` an event from that set with the
  branch's own constructor, so labelling a step by `last_event` loses nothing.
  The axiom check on `segmentRefinement` covers all 35 selectors and
  the whole-run theorem, and `transactionRefinement` has its own axiom check
  covering the initial boundary proofs as well.

[Walk.lean](TraceRefinement/Proof/Walk.lean) checks the exported one-hot
selector list against padding and the 34 event opcodes. Adding a selector
requires updating this proof. Memory replay and continuity still cover every
row, including padding at either boundary and between events. A segment made
entirely of padding has an empty event set and the same initial and final
Quint state.

### Boundary representation

The Rust circuit exporter generates `StarstreamCircuit.Encoding` with the
phase codes, coroutine tags, and packing radix used by the prover.
`txPhaseCode`, `phaseCode`, and `coroutineCode` in
[Encoding.lean](TraceRefinement/Bridge/Encoding.lean) match each Quint constructor
to its Rust encoding.

`Represents` is stated on `Registers`, the named control values of a boundary.
Both ends use the same carried-vector layout. `registers` locates each
position by its before-column in the exported continuity table. Lean checks
that reading the output vector at that position yields the corresponding
after-column. Consecutive rows share a boundary by `ValidRun` continuity.

The representation relates the transaction phase, current coroutine and phase,
call-stack length, effect arena length, visible head, local depth, method
dictionary length, next coordinator, UTXO and token identifiers, and instance depth.

During loading, `Represents.lastInput` equates the ABI flag with Quint's
`last_input_has_abi`, exposed by [lastInputHasAbi](TraceRefinement/Spec/Storage.lean).
It starts true when there are no UTXOs. Loading a UTXO clears it, preloading
a method sets it, and loading a token preserves it. `BeginExecution` requires
the flag to be set and changes the transaction phase to `Running`.

`Represents.output` tracks the output and coordinator cursors, remaining ABI reads and
next ABI ordinal. `SkipConsumed`, `GetStorage` and `GetTokenStorage` advance the cursor
when no ABI reads are pending. `GetStorage` loads the registration count
and resets the ordinal to zero. Each `ReadAbi` increments the ordinal
and decrements the remaining count while the cursor stays fixed.
Once every UTXO and token has been scanned and no ABI reads remain,
`FinalizeCoordinator` increments the coordinator cursor, starting at one.
All other rows preserve that cursor. Quint models the enumeration only.
The proof does not check the trace roots or their hashes.

`FinishTransaction` requires both cursors to have reached their limits,
no pending ABI reads and the turn at `Coord(0)`. It changes the phase from
`Running` to `Finished` and preserves both cursors. Quint's separate
`transaction_complete` action checks the transaction records, including
ownership of input and output tokens. Reaching `Finished` alone does
not establish those checks.

Quint reconstructs transaction IO as it runs. `SetStorage` appends a UTXO or
token input and `PreloadMethod` extends the last UTXO's method list.
`GetStorage` appends a live UTXO with storage from the result root and
an initially empty method list. `ReadAbi` appends a method to that list.
`GetTokenStorage` appends a token with its owner from RAM and storage from the result root.
The bridge exposes the `transaction_statement` projection (`observed_transaction`).
`traceRefinement` and `transactionRefinement` leave the IO digest unconstrained;
`verifiedTransactionRefinement` connects the `COL_IO` chain to
`transactionCommitment` and proves both `observed_transaction` agreement and
`TransactionComplete`.

[ResourceRows.resourceSlots](TraceRefinement/Circuit/ResourceRows.lean) reads
the slot count from the exported `COL_PENDING_RESOURCES_AFTER` family.
`resourceLayout` checks the incoming ID, handle, resolver port and packed
kind widths. [resourceSlotsEq](TraceRefinement/Bridge/Resources.lean)
checks that the count equals Quint's `RESOURCE_SLOTS`.

**Entry IDs.** `BeginExecution` takes its four packed IDs directly from
`COL_PENDING_RESOURCES_AFTER`. Both public refinement theorems require
`ValidTransactionIds` for these rows. Each word must fit in 32 bits and
either be zero or encode a UTXO or token below the corresponding input
allocator. Lean proves that Quint decodes these
words to loaded coroutine IDs or empty slots and that encoding them again recovers the pending
registers. No assumption about an intermediate Quint state is needed.

The exported row alone cannot establish these conditions, so `traceRefinement`,
`segmentRefinement` and `transactionRefinement` take `ValidTransactionIds` as a
premise. [The verifier](../src/transaction_commitment.rs) checks the nonzero IDs
against the statement's input lists, and `verifiedTransactionRefinement`
discharges `EntryIds` automatically by matching the committed `ENTRY` record
and counting the preceding UTXO and token `INPUT` records. Neither the verifier
nor Quint's `begin_execution` orders the slots. The entry coordinator's
`EnterCall` requires the empty slots to be trailing.

**Token output owners.** `ValidTransactionIds` also requires the owner
word on each `GetTokenStorage` row to encode a UTXO. The exported row
reads that word from owner RAM, where zero would mean detached.
[The verifier](../src/transaction_commitment.rs) packs each statement
owner as a UTXO in the output token record, which `verifiedTransactionRefinement`
uses to discharge the owner premise automatically.

[`MethodCounts`](TraceRefinement/Bridge/MethodCounts.lean) relates each readable
ABI count cell to Quint's `abi_method_count` when the UTXO has an entry.
The count includes duplicate registrations. Cells at or above `next_utxo_id`
must read zero because `NewUtxo` and UTXO loads initialize the count in
Quint without writing RAM. `YieldBegin` clears the current UTXO's count. `RegisterMethod`
increments it for the current UTXO and `PreloadMethod` for the last loaded
input, even for duplicate methods. Both counts are bytes, so the
increment cannot wrap in the field and the incoming count must be below 255.
Quint appends the method to the ordered registrations and inserts it into
the enabled set.

[`AbiMethods`](TraceRefinement/Bridge/AbiMethods.lean) relates the readable
cells of `AbiMethodByOrdinal` to Quint's ordered `abi_registrations`.
`RegisterMethod` and `PreloadMethod` write the method's dictionary slot at
the old count. Only ordinals below the list length are constrained, so
`YieldBegin` can reset the ABI without clearing old cells. `ReadAbi` reads
the slot at `[output_cursor - 1, abi_read_ordinal]` and checks its identity
against the method dictionary.

[`MethodMembership`](TraceRefinement/Bridge/MethodMembership.lean) relates
`enabled_methods` to the generation and membership tables. For a UTXO at
generation `g`, a method is enabled exactly when its dictionary slot holds
the stamp `g + 1`. This leaves zero available for unwritten cells. No stamp
can exceed `g + 1`, so incrementing the generation on `YieldBegin` invalidates
every old registration. For a future UTXO both the generation and every
slot still read zero, so both `NewUtxo` and `SetStorage` can start with an
empty method set without a write.
Both `RegisterMethod` and `PreloadMethod` write the current stamp even for a duplicate.
`HasMethod` resolves the handle to a UTXO and checks the stamp at the
selected dictionary slot. The two inverse gadget constraints enforce both
the positive and negative answers. `CallMethod` uses the same resolver
and membership reads and requires the current stamp and an idle target.

[Tokens.lean](TraceRefinement/Bridge/Tokens.lean) relates the token allocator
and initialized token type IDs. For each key in Quint's `token_type_ids`,
the corresponding RAM cell must agree with the map whenever readable.
Both `EnterMint` and token loads establish the binding. The relation leaves cells for absent
keys unconstrained, since zero is also a valid token type ID. At `EnterAttach`,
`PendingAttachment` establishes membership before the proof uses the RAM read.

The same file relates token owner RAM to Quint's `token_owners`. For each
readable token owner cell, zero means detached and a nonzero value is the
packed ID of the owner. Both Quint and the circuit preload input token owners before loading.
`Attach` checks that the previous value is zero before writing the destination
UTXO. For a token in `CallEnterPending`, the first pending word holds
its owner's packed ID. Quint records the owner in the map and puts unit
arguments in the call frame. `EnterAttach` binds a fresh handle in the
token's resolver to that pending ID.

[Resources.lean](TraceRefinement/Bridge/Resources.lean) relates the instance stack and
resource resolver at every segment boundary. During loading the circuit's
instance depth must be zero. During execution, Quint's instance
stack includes the entry coordinator at index zero. The circuit counts only
nested instances. Each readable slot from one through the current depth must
hold the packed ID at the same Quint index. A pop leaves the old RAM
cell outside the active stack.

`ActiveInstance` is a zero-initialized RAM indexed by packed coroutine ID.
Each push checks zero and writes one. Both receive rows read the instance
at the old depth, check its bit is one and clear it. A handler can run
without changing the instance stack, so the raiser stays active.
`ActiveUtxos` requires every stacked UTXO to have its bit set. This proves
the `call_method` guard even when two handles alias the same UTXO. A pop
cannot clear a suspended UTXO's bit because `Invocations` shows that no
UTXO occurs twice on the instance stack.

Resolver addresses pair a holder's packed ID with a local handle. A readable
cell is zero exactly when the key is absent from Quint's map. Otherwise it
holds the packed ID of the mapped instance. On `ReceiveNewResourceHandle`,
[ResourceMemory.lean](TraceRefinement/Circuit/ResourceMemory.lean) uses the
write port's prior-value check to establish freshness. The instance read and
resolver write share the same value column. The bound ID is nonzero because
only `Coord(0)` packs to zero and `ContextIdle` keeps it off the instance
stack.

On `Upcast`, the circuit requires distinct source and result handles. The
source read therefore sees the incoming binding even if the write happens
first. The source has a UTXO or token kind bit set, and the result cell
must be zero before the row writes that same packed ID.

Parent cells encode the Quint parents of allocated scopes. For every valid
method slot, a registration bit of one means the corresponding node registers
that effect. This also covers future node IDs: their registrations start clear,
so push can allocate an empty scope without clearing any registration cells.
Nebula's RAM is zero-initialized and every in-range cell is readable, so
reading a cell does not show that its scope exists. `WellFormed` carries that
instead (see below). Pop gets a nonempty head from its positive local depth,
and skip and entry get it from the circuit's head-inverse row.

The caller supplies the entry representation and signer preload. For effect
dispatch this includes an interpretation of the method slots below the carried
dictionary length that is injective and consistent with method ROM, scope owner
and frame ID cells, and registration bits for those slots. The circuit bounds
every looked-up slot by the dictionary length, so padding entries in the ROM
are never interpreted. If the segment starts during a pending search, its top
effect frame must already agree with the abstract effect identity and
arguments. A raise inside the segment establishes that condition from its own
writes.

The frame memories describe every frame of the call stack: its caller, whether
it is an effect frame, whether it is a constructor call, and the phase, head
and local depth it saved. `RaiseEffect`, `NewUtxo`, `Mint`, `Attach`, `CallMethod`
`CallCoordinator` and `BeginExecution` write them. Constructor and program entry, exit, resume,
return and receive read them back from the top frame.

A result on its way to its receiver waits in the pending-value registers. While
a resume or a call result is pending, the relation requires that the top
frame's expected result is that value. A handler exit and a return put it
there. A constructor, method or coordinator call uses the same registers for its
arguments. Until entry, `PendingCall` relates the top frame's expected
arguments and identity to the pending-value and pending-identity registers.
In `CallEnterPending`, `programCall` uses the same rule for UTXO methods and
coordinators. The pending resource registers encode Quint's `pending_resources`,
with zero for each empty slot. A token attachment passes the owner's ID instead.

`CallCoordinator` forwards up to four resources. The event contains the
caller's handles and their kinds. The pending registers contain the
resolved coroutine IDs. On `EnterCall`, the callee supplies its own handles.
Each active slot must have the kind of the corresponding pending ID.

[ArgumentWrites.lean](TraceRefinement/Circuit/ArgumentWrites.lean) projects
memory replay onto the resolver writes in port order, preserving their
prior-value checks. [ArgumentBindings.lean](TraceRefinement/Bridge/ArgumentBindings.lean)
relates those writes to Quint's updates. Each new binding must replace a
zero cell and writes a nonzero ID. This rules out both an existing binding
and a duplicate handle earlier in the row. Two handles may refer to the
same resource.

`CallMethod` clears all four pending resource IDs. On the Quint side,
`PendingResources` ensures that all four slots are empty at method entry.
A resolver write would require a nonzero kind matching the low bits of
the zero ID, so all four writes are disabled. The row's packed kinds and
handles therefore decode to four empty arguments.

Between a handler's exit and the raiser's resume, the handler keeps the turn
on both sides, as the raiser does during the search. Resume then reads the
caller from the frame and hands the turn back.

### Well-formed Quint states

`WellFormed` is what the proofs need of the Quint state that memory cannot
show. Its fields capture the following facts.

- `loading`: before `begin_execution` the phase is still `Executing` and local
  effect depth is zero. The circuit preserves this depth at entry and the
  entry frame saves a phase a caller can be in. The length of `tx_inputs` equals `next_utxo_id`,
  including the most recent input before its first method is loaded.
- `ArenaLinks`: the visible head and every stored parent name an allocated
  node.
- `LocalScopes`: outside a pending search, the head has enough ancestors to
  account for every locally owned scope. During search, skipping a candidate
  moves the head while preserving the raiser's depth.
- `TokenIdle`: while a token has the turn, local depth is zero and no resume is
  pending.
- `SavedFrames`: every frame saved a phase that is not itself waiting for a
  handler search, a resume, a call result or a resource handle, nor for a
  callee to enter. Its saved head
  and depth are still valid in the arena, and the depth is zero if the caller
  is a token.
- `Enabled`: every UTXO that has or can get the turn has an entry in
  `enabled_methods`: the current coroutine, each frame's caller and each
  scope's owner.
- `Instances`: the instance stack length equals the number of program and
  constructor frames. Only these frames can wait for a call result or a
  resource handle. When the entry script returns, its frame and instance both stay on their stacks.
- `ContextIdle` keeps `Coord(0)`, the transaction context, off the instance
  stack and out of the effect arena's owners. Coordinator allocation starts
  at one. When `Coord(0)` has the turn, it cannot be searching for an effect
  handler or awaiting constructor or call entry.
- `MethodTargets` requires every key of `enabled_methods` to be a UTXO
  below `next_utxo_id`, with entries in both `abi_method_count` and
  `abi_registrations`. Together with `Enabled` this makes all three lookups
  in `register_method` defined.
- [`MethodLifecycle`](TraceRefinement/Spec/MethodLifecycle.lean) gives each
  method-table key a lifecycle entry. A UTXO with an enabled method is
  live, including during registration.
- [`AbiState`](TraceRefinement/Spec/Abi.lean) equates each ABI count with
  its registration list length. While ABI reads remain, control is at
  `Coord(0)` in a running transaction, the output list is nonempty and
  the preceding cursor index identifies an allocated UTXO. Its count
  equals the ordinal plus the number of reads remaining.
- [`OutputInvariant`](TraceRefinement/Spec/Output.lean) gives every allocated
  UTXO an enabled-method set. Its ABI count is zero exactly when the
  set is empty, even with duplicate registrations. A positive count
  therefore implies liveness by `MethodLifecycle`. With a zero count,
  the UTXO is consumed unless it is the last input during loading or
  its body is running or suspended. Calls and effects save that body on
  the call stack. Neither exception applies when the transaction is
  `Running` and control has returned to `Coord(0)`.
- [`Invocations`](TraceRefinement/Spec/Invocations.lean) ties each saved
  turn to the instance stack at the time of the call. A UTXO running its
  own body is the top instance and occurs nowhere below it. No UTXO
  occurs twice on the instance stack. Effect frames
  save a turn without pushing an instance. All stacked UTXOs stay live
  except that `Return` may consume the top one before the caller receives
  its result. This keeps every suspended caller live across a callback.
- `PendingResources` allows nonempty resource arguments only when a coordinator
  is waiting to enter. A UTXO method therefore sees four empty slots in Quint.
- `PendingAttachment` ensures that a token in `CallEnterPending` has a
  type ID and a UTXO owner with an enabled-method set. This lets
  `EnterAttach` bind a handle to the owner.
- [`ResourceTypes`](TraceRefinement/Spec/ResourceTypes.lean) tracks token type
  IDs for all allocated tokens and checks that resource arguments, resolver bindings
  and stacked instances have the required token type or UTXO method-table entry. `TypedArguments` excludes
  coordinators from pending resources, so a supplied ID cannot be the zero
  sentinel. Between `Mint` and `EnterMint`
  the newly pushed token may still lack a type ID.
- `Anchored`: the effect context agrees with the call stack. While the callee
  of a program or constructor frame runs, the head is exactly as many scopes
  above the head the frame saved as the local depth says. Once a callee is
  done, the context is the one its frame saved. Frames link the same way down
  the stack, and a frame expects the unit result until its callee supplies
  one.

`Anchored` is what lets a return keep the head: Quint restores only the local
depth, and with no scope of its own left open the callee sees the head it was
called with. The unit-result part matches the circuit, which forces a unit
result on a return from a constructor or from a token, where Quint compares
against the frame's expected result.

`Enabled` and `Instances` are about the embedding, not the circuit. Quint
fails on a missing map key, an out-of-range list index or a slice past the
end, where the Lean embedding returns a default. A Lean step could then exist
where Quint has none. These are the partial operations in the actions covered by the
34 event opcodes and what makes each defined:

| Operation | Where | Defined by |
| --- | --- | --- |
| `effect_arena[head]`, `replaceAt` at the head | pop, add, skip, handler entry | `ArenaLinks` |
| `call_stack.last()`, `replaceAt` at the top, `pop_last` | skip, handler entry, both constructor entries, program entry, exit, resume, both receive actions, return | `action_allowed` requires a nonempty call stack |
| `ids[i]` and decoded slots | begin execution | There are four IDs and decoding preserves length. |
| `resources[i]`, `resources[i-1]` | coordinator call and program entry | The event has four slots. Validation visits their indices and checks the predecessor only after the first slot. |
| `pending_resources[i]` | program entry | `programCall` equates the encoded list to four pending registers, so indices zero through three are in bounds. |
| `instance_stack.pop_last()` | both receive actions | `Instances` and the positive instance depth |
| `instance_stack.last()` | receive a new handle | The depth decrement and range checks put the top above the entry coordinator. |
| `resource_resolver.get(key)` | upcast, attach, has method, call method and call coordinator | Each resolver read returns a nonzero ID, so `Resolver` establishes membership for every handle read. |
| `enabled_methods.get(target)` | has method and call method | `ResourceTypes` gives every bound UTXO a method-table entry, even if the answer is false. |
| `token_type_ids.get(curr)`, `token_owners.get(curr)` | enter attach | `PendingAttachment` establishes both memberships. |
| `utxo_lifecycle.get(target)` | call method | `MethodLifecycle` establishes both membership and liveness for the enabled target. |
| `utxo_lifecycle.get(Utxo(output_cursor))` | skip consumed and get storage | The cursor is in range. `OutputInvariant` gives the UTXO a method-table entry and `MethodLifecycle` gives it a lifecycle entry. |
| `abi_method_count.get(Utxo(output_cursor))` | get storage | `WellFormed.allocatedUtxo` and `MethodTargets` give the UTXO a count entry. |
| `abi_registrations.get(Utxo(output_cursor - 1))[abi_read_ordinal]` | read ABI | `WellFormed.allocatedUtxo` and `MethodTargets` give the registration entry. `AbiState` and the positive remaining count put the ordinal inside the list. |
| `token_type_ids.get(Token(i))` | get token storage | The scan proves `0 ≤ i < next_token_id`. `ResourceTypes` gives the type entry because `Coord(0)` cannot be awaiting constructor entry. |
| `token_owners.get(Token(i))` | get token storage | The packed UTXO owner is nonzero, so `TokenOwners` gives membership and the matching owner. |
| `tx_outputs.last()` and `replaceAt` | read ABI | `AbiState` guarantees a previous output while reads remain. |
| `enabled_methods.get(curr)` | return by a UTXO | `Enabled` |
| `enabled_methods.get` in `last_input_has_abi` | load a UTXO or begin execution | With no inputs, Quint short-circuits the guard. Otherwise `WellFormed.allocatedUtxo` covers the previous UTXO during loading. |
| `token_owners.get(token)` | load a token | Quint checks key membership before snapshotting the owner. |
| `tx_inputs.last()` and `replaceAt` | preload method | `loading` equates the list length to `next_utxo_id`. The row proves this is positive and addresses the last element. |
| `abi_method_count.get` and the three `setBy` updates | preload method | `WellFormed.allocatedUtxo` and `MethodTargets` establish membership for the last loaded UTXO. |
| `abi_method_count.get(curr)` and the three `setBy` updates | register method | `Enabled` and `MethodTargets` establish membership in the count, registration list and enabled method maps. |

`call_constructor` has no partial operation: it appends to both stacks and
puts entries in maps.

The opcode proofs read these facts from the state before a row. They do not
re-establish them afterwards: the row's Quint step does, by
`wellFormedPreserved`.

The other imported actions have partial operations too, and those are not in
the table. The invariant does not need them defined: a Lean step that Quint
would reject only adds transitions, and `WellFormed` is preserved by those as
well. They have to be audited when an action gets a circuit proof, because a
refinement step must be a step Quint also takes.

`witnessConsistent` shows the entry conditions hold together at a state of a
specification run. Its state is what `begin_execution`, `enter_call` and
`push_effect_handler_frame` produce from `new_tx`: the entry script running
under the entry frame, with one visible scope. The theorem proves that this
state is reachable, that an event opcode is allowed in it, and that it is
represented by a concrete boundary on total memory, with a zero-padded
two-entry method ROM and RAM that is zero apart from the scope's owner. It
does not exhibit a satisfied circuit row. `initialRepresented` and `transactionRefinement` derive the entry conditions
from the exported initial state and the mirrored memory (`initialCarried` and
`initialMemory`), and `verifiedTransactionRefinement` ties the run to
`transactionCommitment` and the finalized per-coroutine trace commitments
(`RootsMatch` and `RootsComplete`). Connecting `initialMemory` to Nightstream's
`Binding.Initial` remains separate work.

### What each opcode proves

| Opcode | Connection to the imported action |
| --- | --- |
| [`Padding`](TraceRefinement/Circuit/Padding.lean) | Every exported continuity link carries the same value across the row. All memory write ports are disabled, including trace commitments. Quint takes no step. |
| `AssertSignedBy` | The signer's two ROM limbs identify the requested member of the starting signer set. |
| `PushEffectHandlerFrame` | Arena length and depth increment over the integers. The new head stores the old head, current owner, and observed frame ID. |
| `AddEffectHandler` | Positive local depth identifies an allocated scope. Writing the registration bit inserts the corresponding dictionary identity in its effect set, including repeated insertion. |
| `PopEffectHandlerFrame` | Positive local depth identifies an allocated head. The head moves to its stored parent, local depth decrements, and the arena retains the node. |
| `RaiseEffect` | The new top frame stores the method slot and eight argument limbs. The Quint state saves the raiser's context and enters the pending phase. |
| `SkipEffectHandler` | The top frame identifies the pending effect. The head-inverse row gives a candidate, and a zero registration bit establishes absence there. Search advances to its parent. |
| `EnterEffectHandler` | The candidate registers the pending effect. Its owner and frame ID come from scope RAM, and all eight argument limbs agree with the pending frame. Entry installs the parent head and resets local depth. |
| `ExitEffectHandler` | The handler body is balanced: local depth is zero. The top frame is an effect frame, and its saved head and depth become the current ones. The result goes to the pending-value registers and into the Quint frame. |
| `ReceiveCallResult` | The caller has the turn: the frame's caller cell equals the current coroutine. The reported result equals the pending value, which is the frame's expected result. Both stacks pop and the caller resumes in its saved phase. |
| `Return` | The phase is `Executing`, `ConstructorExecuting` or `Registering`, the local depth is zero, and the top frame is not an effect frame. The turn goes to the frame's caller with the saved local depth, and the head is kept. The frame stays, with the result recorded in it and in the pending value, and the caller waits in `CallResultPending`, or `NewResourceHandlePending` for a constructor frame. The result is unit on a return from a constructor or from a token. |
| `ResumeEffect` | The reported result equals the pending value, which is the frame's expected result. The frame is popped, and its caller and saved phase, read from frame RAM, become current. |
| `NewUtxo` | The caller is a coordination script in `Executing` or `EffectHandlerExecuting`. The callee is the UTXO with the next identifier, and the allocator advances by one over the integers. The new frame is a constructor frame that saves the caller's phase, head and depth. The callee gets the turn in `CtorEnterPending` with local depth zero, and the arguments and constructor identity go to the pending registers and into the Quint frame. The Quint action is `call_constructor` with `minting` false. |
| `EnterConstructor` | The current UTXO moves from `CtorEnterPending` to `ConstructorExecuting`. The row reads the constructor flag from the top frame. Its arguments and constructor identity match the pending registers and therefore the values the Quint frame expects. The constructor frame stays on the stack. |
| `Mint` | A coordination script calls a token constructor. The callee is the next token. Its allocator advances by one and the UTXO allocator stays unchanged. The frame, instance and pending operands follow the same rules as `NewUtxo`. |
| `EnterMint` | The current token enters the constructor named by the top frame with the expected arguments. The token type ID in the event is written to token type RAM at the current token’s packed ID and recorded in Quint. |
| `ReceiveNewResourceHandle` | The current coroutine is the caller in the top frame. The handle is fresh for that caller and resolves to the popped instance. Both stacks pop and the caller resumes in its saved phase. |
| `Upcast` | The current holder gets a fresh handle for the same instance as the source. Both handles remain bound. |
| `Attach` | The coordinator resolves the token and destination UTXO, claims the detached token, pushes a program frame and the token instance, and gives the token the turn in `CallEnterPending` with local depth zero. |
| `EnterAttach` | The token checks its type ID, binds a fresh local handle to the destination UTXO and enters `Executing` without changing the call or instance stack. |
| `YieldBegin` | An executing UTXO with no open local scopes clears its ABI method count, advances its generation and enters `Registering`. The count write uses the UTXO index decoded from the current coroutine ID. |
| `SetStorage` | Exactly one load bit is set. Both branches take storage from the argument root and advance the corresponding allocator. A UTXO load requires zero tokens and at least one method on the preceding UTXO (if any), then starts an empty ABI. A token load writes the type at the next token's packed ID and preserves the preloaded owner. |
| `BeginExecution` | The last input has an ABI or no UTXO was loaded. The row pushes the entry frame on an empty call stack and hands the script identity, arguments and four packed IDs to the fresh coordinator in `CallEnterPending`. The entry coordinator occupies index zero in Quint and has no instance RAM slot. |
| `GetStorage` | With control at `Coord(0)` and no outstanding ABI reads, the row reads a nonzero method count at the cursor. It emits the live UTXO's storage, advances the cursor and starts reading the ABI at ordinal zero. |
| `GetTokenStorage` | The token index is the cursor minus the UTXO count. The row reads the token type and owner at the packed token ID, emits storage and advances the cursor without changing the ABI counters. |
| `FinishTransaction` | The output cursor equals the sum of the UTXO and token counts, the coordinator cursor equals the coordinator allocator and no ABI reads remain. The transaction enters `Finished`. |
| `FinalizeCoordinator` | With control at `Coord(0)`, the output cursor equals the sum of the UTXO and token counts. The coordinator cursor is below the coordinator allocator and advances by one. |
| `ReadAbi` | The row reads the next registered method of the UTXO just scanned and appends it to the last output. Both counters are bytes, so the decrement and increment cannot wrap. |
| `SkipConsumed` | Control has returned to `Coord(0)` and no ABI reads remain. The row reads a zero method count at the current UTXO index, which implies consumption, then advances the output cursor. |
| `PreloadMethod` | During loading, before any tokens, the row appends the decoded method to the last input UTXO's ABI. Its boundary ID equals both `4 * next_utxo_id - 3` and `4 * index + 1`, so the count and membership writes target that input. |
| `RegisterMethod` | A UTXO in `ConstructorExecuting` or `Registering` registers the method decoded from the row's hash limbs, stamps the selected slot, increments its ABI count and continues in `Registering`. |
| `HasMethod` | The caller’s handle resolves to a UTXO. The result is true exactly when the method decoded from the row belongs to that UTXO’s enabled set. The Quint state is unchanged. |
| `CallMethod` | A coordinator resolves a handle to a live UTXO outside the instance stack with the requested method enabled. It pushes a program frame and the target instance. The UTXO gets the turn in `CallEnterPending` with the method identity and arguments in the pending registers. |
| `CallCoordinator` | A coordinator allocates the next coordinator, pushes a program frame and instance, and hands over the script identity and arguments in `CallEnterPending`. Active resource slots form a prefix. Each reads a caller-local handle and forwards the resolved UTXO or token ID with the matching kind. |
| `EnterCall` | A UTXO or coordinator moves from `CallEnterPending` to `Executing`. The identity and arguments match the top program frame through the pending registers. The callee binds each supplied resource to a fresh, distinct local handle. UTXO methods receive no resources. |

[ExecutionRows.lean](TraceRefinement/Circuit/ExecutionRows.lean) derives selector, phase, register and
range facts from the exported R1CS rows.
[StorageRows.lean](TraceRefinement/Circuit/StorageRows.lean) proves the load split,
allocator updates, ABI flag transitions and token write address.
[OutputRows.lean](TraceRefinement/Circuit/OutputRows.lean) proves the cursor bound,
the UTXO count address, the packed token ID and the increments of both cursors.
[CoordinatorRows.lean](TraceRefinement/Circuit/CoordinatorRows.lean) relates the packed
resource kinds to resolver reads and the pending IDs.
[EffectFrame.lean](TraceRefinement/Bridge/EffectFrame.lean),
[EffectMemory.lean](TraceRefinement/Circuit/EffectMemory.lean) and
[FrameMemory.lean](TraceRefinement/Circuit/FrameMemory.lean) relate the active stack and scope
ports to replay. [CallFrames.lean](TraceRefinement/Bridge/CallFrames.lean) relates the frame
memories to the Quint call stack. [DispatchContext.lean](TraceRefinement/Bridge/DispatchContext.lean) carries the
dictionary, scope tables, and pending frame across boundaries.
[Scopes.lean](TraceRefinement/Spec/Scopes.lean) holds the scope and saved-frame invariants and
[CallStack.lean](TraceRefinement/Spec/CallStack.lean) the list facts about the top frame.
[Operands.lean](TraceRefinement/Bridge/Operands.lean) decodes Rust's hexadecimal event
identities and the four centered field words of an argument or result root. Its `fieldHalf`
theorem ties Quint's `FIELD_HALF` to the exported field modulus, so the build fails if the
specification and the circuit stop agreeing on the field.
[Actions.lean](TraceRefinement/Spec/Actions.lean),
[BeginExecution.lean](TraceRefinement/Spec/BeginExecution.lean) and
[Storage.lean](TraceRefinement/Spec/Storage.lean) prove the corresponding Veil transitions.
