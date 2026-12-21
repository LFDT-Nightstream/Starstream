# Interleaving circuit refinement in Lean

The proof covers all 35 selectors. Each non-padding row determines an event
accepted by [Starstream.step](../../starstream-interleaving-spec/spec/Starstream.lean).
For guest events it also proves which coroutine records the event. Padding
leaves the abstract state unchanged.

## Running

From the repository root with Cargo and Elan installed, run

```sh
starstream-interleaving-prover/refinement/check.sh
```

This regenerates the circuit export, checks range obligations and shared Lake
pins, then builds the proof and Rust fixture checks. After the first export,
run `lake build` here to recheck changes to the proof or specification.

## Audit Surface

A reviewer only needs to audit the theorem statements and definitions they reference; proofs under `TraceRefinement/Proof/` are checked by Lean and guarded by `#print axioms` (`[propext, Classical.choice, Quot.sound]`).

- **[TraceRefinement.lean](TraceRefinement.lean)** — public theorems and axiom guards:
  - `verifiedTransactionRefinement`: end-to-end theorem. An accepted run whose final `COL_IO` digest matches `transactionCommitment compress stmt roots` either exhibits an explicit compression collision/zero-IV preimage (`IoHashBreak`), or refines a `TransactionComplete` execution matching `toSpecStatement stmt` with per-coroutine trace commitments matching `roots` (`RootsMatch`, `RootsComplete`).
  - `verifiedTraceAccepted` derives an event list matching the non-padding rows in order and accepted by `Starstream.verify_trace`, subject to the same hash-break alternative. For every coroutine, `Starstream.owned_events` on that same replay yields exactly `(coroutineEvents rows c).map GuestEvent.toEvent`. Both `verify_trace` and the Rust replay executable use `Starstream.verify`. JSON decoding is outside the proof.
  - `coroutineTraceAgreement`: binds a finalized coroutine root to an external guest VM's `GuestEvent` stream up to `FoldBreak`.
  - `initialRepresented` proves `Fresh`, `Preloaded` and `Represents` for the initial state given a duplicate-free method dictionary shorter than the field modulus.
  - `transactionRefinement` proves forward simulation from `initialCarried` and `initialMemory` under the same dictionary assumptions. It assumes `ValidTransactionIds` for the run. `verifiedTransactionRefinement` derives this condition from IO record equality.
  - `traceRefinement` and `segmentRefinement` require `Preloaded` on the run's initial memory, `Represents` and `WellFormed` at the simulation entry, and `ValidTransactionIds` for the rows being simulated.
  - `wellFormedInitial`, `wellFormedPreserved`, `wellFormedReachable` establish the invariant for native execution. `witnessConsistent` checks non-vacuity of `Represents`.
- **[Statement.lean](TraceRefinement/Statement.lean)** (plus re-exported definitions in `Bridge/` and `Circuit/`) — proof-free theorem vocabulary: `Represents`, `MatchingStep`, `initialCarried`, `initialMemory`, `initialTransaction`, `ValidStatement`, `transactionCommitment`, `toSpecStatement`, `RootsMatch`, `RootsComplete`, `GuestEvent`, `coroutineEvents`, `ImplementsCompression`, `IoHashBreak`, and `FoldBreak`.
- **[GuestEvents.lean](TraceRefinement/Bridge/GuestEvents.lean)** decodes the committed payload into a specification event. `rowEvent` calls `GuestEvent.toEvent` for all 27 guest opcodes. Only the seven opcodes without a guest payload use `hostEvent`.
- **[Starstream.lean](../../starstream-interleaving-spec/spec/Starstream.lean)** defines the event and the executable transition. `Starstream.event_owner` determines the owner from the event and the states before and after the step.
- **[Statement.lean](TraceRefinement/Statement.lean)** defines `MatchingStep`, which requires `MatchesEvent w e`, `Starstream.step s e = some t` and `GuestAgreement w s e t` for the same event. `GuestAgreement` equates the decoded guest entry with that owner and event, including the absence of an entry for host-only steps.

| Directory | Role |
| --- | --- |
| `TraceRefinement/Circuit/` | Exported R1CS row, port, and memory-replay facts (no spec imports). |
| `TraceRefinement/Spec/` | Step lemmas and inductive reachability invariant `WellFormed` (no circuit imports). |
| `TraceRefinement/Bridge/` | Relations and encodings connecting circuit state/commitments to the specification. |
| `TraceRefinement/Proof/` | Internal per-opcode simulation proofs and trace inductions. |

## Rust ↔ Lean Bridge and Drift Surface

### Auto-exported by `export_lean` ([src/batch/lean.rs](../src/batch/lean.rs))
Regenerated on every `check.sh` run into `../lean/StarstreamCircuit/`:
- R1CS constraints, column families, memory port descriptors, and continuity links (`pgl_application::export_lean`).
- Phase codes, coroutine ID radix and kind tags, transaction IO tags, and guest `EventKind` tags (`Encoding.lean`).
- Initial carried register vector for an empty dictionary (`InitialState.lean`, backed by the Rust test `initial_state_depends_only_on_dictionary_length`).
- Verifier and guest-event test vectors (`VerifierFixtures.lean`).

### Hand-mirrored in Lean (must stay in sync with Rust)
- **Coroutine IDs:** [`coroutineCode`](TraceRefinement/Bridge/Encoding.lean) maps `CoroutineId` constructors to exported Rust kind tags. The exporter generates the packing formula and checks it against Rust's [`checked_encoded`](../src/ivc_state.rs) for indices 0 and 1 of each kind.
- **Initial memory preload:** `initialMemory` ([Statement.lean](TraceRefinement/Statement.lean)) mirrors `transaction_preload` ([src/memory.rs](../src/memory.rs)) over zero-initialized ROM/RAM. Not yet formally connected to Nightstream's `Binding.Initial`; `methods.Nodup` reflects Rust's strictly sorted method dictionary check.
- **Verifier IO commitment & statement checks:** `ValidStatement`, `statementRecords`, `transactionCommitment`, and `toSpecStatement` ([IoCommitment.lean](TraceRefinement/Bridge/IoCommitment.lean)) mirror [src/transaction_commitment.rs](../src/transaction_commitment.rs). Guarded against drift on valid and malformed sample transactions by [VerifierFixtures.lean](VerifierFixtures.lean).
- **Guest event block layout:** `GuestEvent.blocks` ([GuestEventRows.lean](TraceRefinement/Circuit/GuestEventRows.lean)) mirrors `starstream_interleaving_spec::events::encode`. Checked across all 27 event tags by [VerifierFixtures.lean](VerifierFixtures.lean).
- **Event operands** — [Operands.lean](TraceRefinement/Bridge/Operands.lean) mirrors the eight-limb identities and canonical field words used by [replay](../../starstream-interleaving-spec/spec/Replay.lean). The executable specification rejects missing lookups. The simulation proves the required bounds and membership.

## Out of Scope / Unmodeled Boundaries

- **Cryptographic proof system & Poseidon2 permutation:** The theorems assume `circuit.ValidRun` (R1CS satisfaction, carried continuity, and memory `Replay`) rather than verifying Nightstream/Nebula folding and polynomial commitments. Likewise, Poseidon2 is not proved against the exported permutation constraints: `verifiedTransactionRefinement` is parameterized over `compress : Compress` via `ImplementsCompression compress w`, and sponge binding holds up to an explicit collision or zero-IV preimage on evaluated queries (`IoHashBreak`, `FoldBreak`).
- **Guest VM execution:** Coroutine execution (Wasm semantics and component-model ABI / template encoding) is not modeled here. The boundary is the per-coroutine `GuestEvent` trace committed in `VerifierRoots` (`RootsMatch` and `coroutineTraceAgreement`); a separate guest VM proof must establish that each coroutine's code produces its committed `GuestEvent` stream.
- **Ledger & outer transaction validity:** Only single-transaction interleaving and intra-transaction IO consistency (`ValidStatement`, `transaction_statement`, `TransactionComplete`) are modeled. Ledger UTXO-set membership, cross-transaction double-spend prevention, signature verification producing `stmt.signers`, and script/code-hash authorization against ledger state belong to the outer ledger layer.
