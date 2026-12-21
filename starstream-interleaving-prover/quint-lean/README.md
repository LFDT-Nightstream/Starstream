# Interleaving Circuit → Quint Refinement (Lean 4)

Formal forward-simulation proof checking all 35 selectors of the exported interleaving circuit against the imported Quint specification (`starstream-interleaving-spec`). Non-padding rows step Quint; padding rows stutter.

## Running

Install the pinned Quint CLI once and run the check script from the repository root:

```sh
npm ci --prefix starstream-interleaving-spec
starstream-interleaving-prover/quint-lean/check.sh
```

`check.sh` regenerates the Lean circuit export (`../lean/check.sh`), checks shared Lake manifest pins against `../lean/lake-manifest.json` (see [lakefile.toml](lakefile.toml) for the Lean 4.35/4.36 compatibility pins), compiles [lean_bridge.qnt](lean_bridge.qnt) to `lean_bridge.json`, and checks [TraceRefinement.lean](TraceRefinement.lean) and [VerifierFixtures.lean](VerifierFixtures.lean).

For VS Code, run `check.sh` once so `lean_bridge.json` exists, then open [TraceRefinement.lean](TraceRefinement.lean) (use **Lean 4: Restart File** after regenerating `lean_bridge.json` or the circuit export).

## Audit Surface

A reviewer only needs to audit the theorem statements and definitions they reference; proofs under `TraceRefinement/Proof/` are checked by Lean and guarded by `#print axioms` (`[propext, Classical.choice, Quot.sound]`).

- **[TraceRefinement.lean](TraceRefinement.lean)** — public theorems and axiom guards:
  - `verifiedTransactionRefinement`: end-to-end theorem. An accepted run whose final `COL_IO` digest matches `transactionCommitment compress stmt roots` either exhibits an explicit compression collision/zero-IV preimage (`IoHashBreak`), or refines a `TransactionComplete` Quint execution matching `toQuintStatement stmt` with per-coroutine trace commitments matching `roots` (`RootsMatch`, `RootsComplete`).
  - `coroutineTraceAgreement`: binds a finalized coroutine root to an external guest VM's `GuestEvent` stream up to `FoldBreak`.
  - `initialRepresented` proves `Fresh`, `Preloaded` and `Represents` for the initial state given a duplicate-free method dictionary shorter than the field modulus.
  - `transactionRefinement` proves forward simulation from `initialCarried` and `initialMemory` under the same dictionary assumptions. It assumes `ValidTransactionIds` for the run. `verifiedTransactionRefinement` derives this condition from IO record equality.
  - `traceRefinement` and `segmentRefinement` require `Preloaded` on the run's initial memory, `Represents` and `WellFormed` at the simulation entry, and `ValidTransactionIds` for the rows being simulated.
  - `branchRecordsEvent`, `wellFormedInitial`, `wellFormedPreserved`, `wellFormedReachable`, `witnessConsistent`: `lean_bridge` event-tag soundness, Quint reachability invariant, and non-vacuity witness for `Represents`.
- **[Statement.lean](TraceRefinement/Statement.lean)** (plus re-exported definitions in `Bridge/` and `Circuit/`) — proof-free theorem vocabulary: `Represents`, `MatchingStep`, `initialCarried`, `initialMemory`, `initialTransaction`, `ValidStatement`, `transactionCommitment`, `toQuintStatement`, `RootsMatch`, `RootsComplete`, `GuestEvent`, `coroutineEvents`, `ImplementsCompression`, `IoHashBreak`, and `FoldBreak`.
- **[lean_bridge.qnt](lean_bridge.qnt)** — thin Quint wrapper recording each action's arguments in `last_event` so Veil transitions carry explicit event labels.

| Directory | Role |
| --- | --- |
| `TraceRefinement/Circuit/` | Exported R1CS row, port, and memory-replay facts (no Quint imports). |
| `TraceRefinement/Spec/` | Imported Quint module and inductive reachability invariant `WellFormed` (no circuit imports). |
| `TraceRefinement/Bridge/` | Relations and encodings connecting circuit state/commitments to Quint. |
| `TraceRefinement/Proof/` | Internal per-opcode simulation proofs and trace inductions. |

## Rust ↔ Lean Bridge and Drift Surface

### Auto-exported by `export_lean` ([src/batch/lean.rs](../src/batch/lean.rs))
Regenerated on every `check.sh` run into `../lean/StarstreamCircuit/`:
- R1CS constraints, column families, memory port descriptors, and continuity links (`pgl_application::export_lean`).
- Phase codes, coroutine ID radix and kind tags, transaction IO tags, and guest `EventKind` tags (`Encoding.lean`).
- Initial carried register vector for an empty dictionary (`InitialState.lean`, backed by the Rust test `initial_state_depends_only_on_dictionary_length`).
- Verifier and guest-event test vectors (`VerifierFixtures.lean`).

### Hand-mirrored in Lean (must stay in sync with Rust)
- **Coroutine IDs:** [`coroutineCode`](TraceRefinement/Bridge/Encoding.lean) maps Quint constructors to exported Rust kind tags. The exporter generates the packing formula and checks it against Rust's [`checked_encoded`](../src/ivc_state.rs) for indices 0 and 1 of each kind.
- **Initial memory preload:** `initialMemory` ([Statement.lean](TraceRefinement/Statement.lean)) mirrors `transaction_preload` ([src/memory.rs](../src/memory.rs)) over zero-initialized ROM/RAM. Not yet formally connected to Nightstream's `Binding.Initial`; `methods.Nodup` reflects Rust's strictly sorted method dictionary check.
- **Verifier IO commitment & statement checks:** `ValidStatement`, `statementRecords`, `transactionCommitment`, and `toQuintStatement` ([IoCommitment.lean](TraceRefinement/Bridge/IoCommitment.lean)) mirror [src/transaction_commitment.rs](../src/transaction_commitment.rs). Guarded against drift on valid and malformed sample transactions by [VerifierFixtures.lean](VerifierFixtures.lean).
- **Guest event block layout:** `GuestEvent.blocks` ([GuestEventRows.lean](TraceRefinement/Circuit/GuestEventRows.lean)) mirrors `starstream_interleaving_spec::events::encode`. Checked across all 27 event tags by [VerifierFixtures.lean](VerifierFixtures.lean).
- **Quint value & partial-operation bridge:** [Operands.lean](TraceRefinement/Bridge/Operands.lean) mirrors Rust's hex identity and centered field-word encoding (`fieldHalf` checks `FIELD_HALF` against the circuit modulus). The Lean embedding totalizes partial Quint operations. The simulation proofs establish their definedness using [`WellFormed`](TraceRefinement/Spec/Invariant.lean), `Represents`, action guards and circuit constraints. The embedding may admit additional transitions outside the simulated execution.

## Out of Scope / Unmodeled Boundaries

- **Cryptographic proof system & Poseidon2 permutation:** The theorems assume `circuit.ValidRun` (R1CS satisfaction, carried continuity, and memory `Replay`) rather than verifying Nightstream/Nebula folding and polynomial commitments. Likewise, Poseidon2 is not proved against the exported permutation constraints: `verifiedTransactionRefinement` is parameterized over `compress : Compress` via `ImplementsCompression compress w`, and sponge binding holds up to an explicit collision or zero-IV preimage on evaluated queries (`IoHashBreak`, `FoldBreak`).
- **Guest VM execution:** Coroutine execution (Wasm semantics and component-model ABI / template encoding) is not modeled here. The boundary is the per-coroutine `GuestEvent` trace committed in `VerifierRoots` (`RootsMatch` and `coroutineTraceAgreement`); a separate guest VM proof must establish that each coroutine's code produces its committed `GuestEvent` stream.
- **Ledger & outer transaction validity:** Only single-transaction interleaving and intra-transaction IO consistency (`ValidStatement`, `observed_transaction`, `TransactionComplete`) are modeled. Ledger UTXO-set membership, cross-transaction double-spend prevention, signature verification producing `stmt.signers`, and script/code-hash authorization against ledger state belong to the outer ledger layer.
