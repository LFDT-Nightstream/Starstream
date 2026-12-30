import TraceRefinement.Proof.Walk
import TraceRefinement.Proof.Initial
import TraceRefinement.Proof.IoCommitment
import TraceRefinement.Proof.Witness
import TraceRefinement.Proof.Replay

/-! The public theorems. Their statements use only `TraceRefinement/Statement.lean`;
the proofs live under `TraceRefinement/Proof/`. -/

open StarstreamCircuit Starstream
open ProtogaLattice.Protocols.Memory.MemoryTrace (MemoryState Replay)
open CircuitRow (word)
open SignerROM (assertSignedBySelector requestedSigner)
open SignerBridge (Preloaded signerMember)
open PGLApplication (F)
open PopEffectHandlerFrame (popEffectHandlerFrameSelector effectDepthBefore effectDepthAfter)

namespace TraceRefinement

/-- Forward simulation for an accepted run. Padding preserves the represented state
and takes no specification step. The transaction supplies the signer preload and
valid packed entry IDs and token output owners. -/
theorem traceRefinement {input output initial final rows} (s : SpecState)
    (run : circuit.ValidRun input output initial final rows)
    (preload : Preloaded initial s.tx_signers)
    (rep : Represents (registers input) initial s) (wf : WellFormed s)
    (ids : ValidTransactionIds rows) :
    ∃ t, Steps MatchingStep s (eventRows rows) t ∧ Represents (registers output) final t ∧ WellFormed t ∧
      Preloaded final t.tx_signers := by
  obtain ⟨t, steps, boundary, wfOut, sameSigners⟩ := Proof.walk rows run.1 run.2.1 run.2.2.2.1 (BoundaryReplay.replayRows.mpr run.2.2.2.2)
    (fun w hw => (run.2.2.1 w hw).1) ids
    (fun _ hw active => signerMember run hw active preload) rep wf
  exact ⟨t, steps, boundary, wfOut, sameSigners ▸ SignerBridge.preloadPreserved (BoundaryReplay.replayRows.mpr run.2.2.2.2) preload⟩

/-- A segment may be surrounded by arbitrary opcodes. Its memory
boundaries are obtained from replay of the full run. -/
theorem segmentRefinement {input output initial final} (prior : List circuit.Assignment)
    (w : circuit.Assignment) (tail later : List circuit.Assignment)
    (run : circuit.ValidRun input output initial final (prior ++ (w :: tail) ++ later))
    (ids : ValidTransactionIds (w :: tail)) :
    ∃ m f, Replay initial (prior.flatMap circuit.events) m ∧ Replay f (later.flatMap circuit.events) final ∧
      ∀ (s : SpecState), Preloaded initial s.tx_signers → Represents (registers (circuit.stateIn w)) m s → WellFormed s →
        ∃ t, Steps MatchingStep s (eventRows (w :: tail)) t ∧
          Represents (registers (circuit.stateOut ((w :: tail).getLast (by simp)))) f t ∧ WellFormed t ∧
          Preloaded f t.tx_signers := by
  obtain ⟨m, f, before, segment, after⟩ := BoundaryReplay.slice prior w tail later run
  exact ⟨m, f, before, after, fun s preload rep wf =>
    traceRefinement s segment (SignerBridge.preloadPreserved before preload) rep wf ids⟩

/-- The verifier's initial carried state and preloaded memory satisfy all entry
conditions of `traceRefinement` for `initialTransaction`. -/
theorem initialRepresented (methods : List MethodHash) (signers : List UInt64) (owners : List UInt32)
    (small : methods.length < ProtogaLattice.Params.v1Modulus)
    (unique : methods.Nodup) :
    Fresh (initialTransaction owners signers) ∧
      Preloaded (initialMemory methods signers owners) (initialTransaction owners signers).tx_signers ∧
      Represents (registers (initialCarried methods.length)) (initialMemory methods signers owners)
        (initialTransaction owners signers) :=
  ⟨Proof.initialFresh owners signers, Proof.initialPreloaded methods signers owners,
    Proof.initialRepresented methods signers owners small unique⟩

/-- Whole-transaction refinement from the verifier's initial state and memory image:
the caller supplies no `Represents`, `WellFormed` or `Preloaded` hypotheses.
If the final carried phase is `Finished`, the reached abstract state is `Finished`. -/
theorem transactionRefinement {output final rows}
    (methods : List MethodHash) (signers : List UInt64) (owners : List UInt32)
    (small : methods.length < ProtogaLattice.Params.v1Modulus)
    (unique : methods.Nodup)
    (run : circuit.ValidRun (initialCarried methods.length) output (initialMemory methods signers owners) final rows)
    (ids : ValidTransactionIds rows) :
    ∃ t, Steps MatchingStep (initialTransaction owners signers) (eventRows rows) t ∧
      Represents (registers output) final t ∧ WellFormed t ∧ Preloaded final t.tx_signers ∧
      ((registers output).txPhase = txPhaseCode .Finished → t.tx_phase = .Finished) := by
  obtain ⟨fresh, preload, rep⟩ := initialRepresented methods signers owners small unique
  obtain ⟨t, steps, repOut, wfOut, preloadOut⟩ :=
    traceRefinement _ run preload rep (.initial fresh) ids
  refine ⟨t, steps, repOut, wfOut, preloadOut, fun fin => ?_⟩
  have eq := fin.symm.trans repOut.txPhase
  revert eq
  cases t.tx_phase <;> decide

/-- A circuit run matching the verifier's IO commitment refines a complete
transaction with the supplied statement and per-coroutine trace commitments,
unless the evaluated compression queries exhibit a collision or zero-IV preimage.

`compressionCorrect` is an external hypothesis. The proof does not derive
compression correctness from the exported permutation constraints. -/
theorem verifiedTransactionRefinement {compress : Compress} {output : List F} {final : MemoryState}
    {rows : List circuit.Assignment}
    (methods : List MethodHash) (stmt : VerifierStatement) (roots : VerifierRoots)
    (small : methods.length < ProtogaLattice.Params.v1Modulus)
    (unique : methods.Nodup)
    (valid : ValidStatement stmt roots)
    (run : circuit.ValidRun (initialCarried methods.length) output
      (initialMemory methods stmt.signers (statementOwners stmt)) final rows)
    (compressionCorrect : ∀ w ∈ rows, ImplementsCompression compress w)
    (committed : ioDigest output = transactionCommitment compress stmt roots) :
    IoHashBreak compress rows stmt roots ∨
      (ValidTransactionIds rows ∧
        rows.filterMap rowIoRecord = statementRecords stmt roots ∧
        RootsMatch compress rows roots ∧
        ∃ t, Steps MatchingStep
            (initialTransaction (statementOwners stmt) stmt.signers) (eventRows rows) t ∧
          Represents (registers output) final t ∧
          WellFormed t ∧
          Preloaded final t.tx_signers ∧
          RootsComplete roots t ∧
          Starstream.transaction_statement t = some (toSpecStatement stmt) ∧
          TransactionComplete t) :=
  Proof.verifiedTransactionRefinement methods stmt roots small unique valid run compressionCorrect committed

/-- Unless the evaluated compression queries exhibit a hash break, the executable
specification accepts a trace matching every non-padding row in order.
For every coroutine, its events in that replay are precisely the decoded
events used to compute its trace commitment. -/
theorem verifiedTraceAccepted {compress : Compress} {output : List F} {final : MemoryState}
    {rows : List circuit.Assignment}
    (methods : List MethodHash) (stmt : VerifierStatement) (roots : VerifierRoots)
    (small : methods.length < ProtogaLattice.Params.v1Modulus)
    (unique : methods.Nodup)
    (valid : ValidStatement stmt roots)
    (run : circuit.ValidRun (initialCarried methods.length) output
      (initialMemory methods stmt.signers (statementOwners stmt)) final rows)
    (compressionCorrect : ∀ w ∈ rows, ImplementsCompression compress w)
    (committed : ioDigest output = transactionCommitment compress stmt roots) :
    IoHashBreak compress rows stmt roots ∨
      ∃ events, List.Forall₂ MatchesEvent (eventRows rows) events ∧
        Starstream.verify_trace (toSpecStatement stmt) events = true ∧
        ∀ c, Starstream.owned_events (initialTransaction (statementOwners stmt) stmt.signers) events c =
          some ((coroutineEvents rows c).map (·.toEvent)) := by
  rcases verifiedTransactionRefinement methods stmt roots small unique valid run compressionCorrect committed with
    brk | ⟨_, _, _, t, steps, _, _, _, _, observed, complete⟩
  · exact .inl brk
  · exact .inr (Proof.verifyTraceOfSteps (fun w hw => (run.2.2.1 w hw).1) steps observed complete)

/-- Compose a finalized per-coroutine root from `RootsMatch` with an external guest VM execution
trace `guest` for coroutine `c`: if the guest VM commits to the same root
`coroutineCommitment compress rows c`, then either the evaluated compression queries exhibit an
explicit collision or zero-IV preimage (`FoldBreak`), or `coroutineEvents rows c = guest`. -/
theorem coroutineTraceAgreement {compress : Compress} {rows : List circuit.Assignment}
    {c : CoroutineId} {guest : List GuestEvent}
    (same : coroutineCommitment compress rows c = guestCommitment compress guest) :
    FoldBreak compress (coroutineBlocks rows c) (guestEventBlocks guest) ∨
      coroutineEvents rows c = guest :=
  (guestEvents_eq_or_break same).symm

/-- Every successful specification step preserves the state invariant. -/
theorem wellFormedPreserved {s t : SpecState} {e : Starstream.Event}
    (wf : WellFormed s) (step : Starstream.step s e = some t) : WellFormed t :=
  wf.step step

/-- A fresh transaction is well formed: `new_tx`, or `new_transaction` with any input token
owners and signers, before any event. -/
theorem wellFormedInitial (s : SpecState) (start : Fresh s) : WellFormed s :=
  .initial start

/-- Every state the specification reaches from a fresh transaction is well formed, so the
`WellFormed` hypothesis of the refinement theorems holds for any state of a specification run. -/
theorem wellFormedReachable (s : SpecState) (reachable : Reachable s) : WellFormed s :=
  reachable.wellFormed

/-- info: 'TraceRefinement.wellFormedReachable' depends on axioms: [propext, Classical.choice, Quot.sound] -/
#guard_msgs in
#print axioms wellFormedReachable

/-- The entry conditions hold together at a state of a specification run. The witness state is
what `begin_execution`, `enter_call` and `push_effect_handler_frame` produce from `new_tx`: the
entry script is running under the entry frame, with one visible scope and no registered effects.
It is reachable, an event opcode is allowed in it, and it is represented on total memory:
every cell is readable, the method ROM is padded with zeros beyond its two slots, and the RAM is
zero apart from the scope's owner. -/
theorem witnessConsistent :
    Reachable witnessState ∧ Allowed witnessState .PushEffectHandlerFrame ∧
      Represents (registers witnessCarried) witnessMemory witnessState :=
  ⟨Proof.witnessReachable, Proof.witnessAllowed, Proof.witnessRepresented⟩

/-- info: 'TraceRefinement.witnessConsistent' depends on axioms: [propext, Classical.choice, Quot.sound] -/
#guard_msgs in
#print axioms witnessConsistent

/-- info: 'TraceRefinement.segmentRefinement' depends on axioms: [propext, Classical.choice, Quot.sound] -/
#guard_msgs in
#print axioms segmentRefinement

/-- info: 'TraceRefinement.transactionRefinement' depends on axioms: [propext, Classical.choice, Quot.sound] -/
#guard_msgs in
#print axioms transactionRefinement

/-- info: 'TraceRefinement.verifiedTransactionRefinement' depends on axioms: [propext, Classical.choice, Quot.sound] -/
#guard_msgs in
#print axioms verifiedTransactionRefinement

/-- info: 'TraceRefinement.verifiedTraceAccepted' depends on axioms: [propext, Classical.choice, Quot.sound] -/
#guard_msgs in
#print axioms verifiedTraceAccepted

/-- info: 'TraceRefinement.coroutineTraceAgreement' depends on axioms: [propext, Classical.choice, Quot.sound] -/
#guard_msgs in
#print axioms coroutineTraceAgreement

/-- info: 'TraceRefinement.wellFormedPreserved' depends on axioms: [propext, Classical.choice, Quot.sound] -/
#guard_msgs in
#print axioms wellFormedPreserved

end TraceRefinement
