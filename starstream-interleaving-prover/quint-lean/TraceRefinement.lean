import TraceRefinement.Proof.Walk
import TraceRefinement.Proof.BranchEvent
import TraceRefinement.Proof.Witness

/-! The public theorems. Their statements use only `TraceRefinement/Statement.lean`;
the proofs live under `TraceRefinement/Proof/`. -/

open Veil StarstreamCircuit lean_bridge
open ProtogaLattice.Protocols.Memory.MemoryTrace (MemoryState Replay)
open CircuitRow (word)
open SignerROM (assertSignedBySelector requestedSigner)
open SignerBridge (Preloaded signerMember)
open PGLApplication (F)
open PopEffectHandlerFrame (popEffectHandlerFrameSelector effectDepthBefore effectDepthAfter)

namespace TraceRefinement

/-- Forward simulation for any sequence of rows of the supported opcodes, from a represented
input to a represented output. The transaction supplies the signer preload and
valid packed entry IDs and token output owners. -/
theorem traceRefinement {input output initial final rows} (s : SpecState)
    (run : circuit.ValidRun input output initial final rows)
    (preload : Preloaded initial s.state.tx_signers)
    (rep : Represents (registers input) initial s) (wf : WellFormed s)
    (supported : ∀ w ∈ rows, Supported w) (ids : ValidTransactionIds rows) :
    ∃ t, Steps (MatchingStep (traceEvents rows)) s rows t ∧ Represents (registers output) final t ∧ WellFormed t ∧
      Preloaded final t.state.tx_signers := by
  obtain ⟨t, steps, boundary, wfOut, sameSigners⟩ := Proof.walk rows run.1 run.2.1 run.2.2.2.1 (BoundaryReplay.replayRows.mpr run.2.2.2.2)
    (fun w hw => (run.2.2.1 w hw).1) supported ids
    (fun _ hw => Proof.traceEvents_available hw) (fun _ hw active => signerMember run hw active preload) rep wf
  exact ⟨t, steps, boundary, wfOut, sameSigners ▸ SignerBridge.preloadPreserved (BoundaryReplay.replayRows.mpr run.2.2.2.2) preload⟩

/-- A supported segment may be surrounded by arbitrary opcodes. Its memory
boundaries are obtained from replay of the full run. -/
theorem segmentRefinement {input output initial final} (prior : List circuit.Assignment)
    (w : circuit.Assignment) (tail later : List circuit.Assignment)
    (run : circuit.ValidRun input output initial final (prior ++ (w :: tail) ++ later))
    (supported : ∀ row ∈ w :: tail, Supported row) (ids : ValidTransactionIds (w :: tail)) :
    ∃ m f, Replay initial (prior.flatMap circuit.events) m ∧ Replay f (later.flatMap circuit.events) final ∧
      ∀ (s : SpecState), Preloaded initial s.state.tx_signers → Represents (registers (circuit.stateIn w)) m s → WellFormed s →
        ∃ t, Steps (MatchingStep (traceEvents (w :: tail))) s (w :: tail) t ∧
          Represents (registers (circuit.stateOut ((w :: tail).getLast (by simp)))) f t ∧ WellFormed t ∧
          Preloaded f t.state.tx_signers := by
  obtain ⟨m, f, before, segment, after⟩ := BoundaryReplay.slice prior w tail later run
  exact ⟨m, f, before, after, fun s preload rep wf =>
    traceRefinement s segment (SignerBridge.preloadPreserved before preload) rep wf supported ids⟩

/-- Any step of the imported system records the event it consumed: the new `last_event` is drawn
from `events` and has the constructor of the branch taken. `eventSystem` relies on this to label
a step by `last_event` without naming the branch. -/
theorem branchRecordsEvent {events : EventSet} {s t : SpecState} {branch : Label events}
    (step : BridgeStep events s branch t) : t.last_event ∈ events ∧ Takes branch t.last_event :=
  Proof.branchRecordsEvent step

/-- Every step of the imported system keeps the Quint state well formed, whatever circuit it is
compared with. The system has every action of the specification, so this covers the steps
around a supported segment too. -/
theorem wellFormedPreserved {events : EventSet} {s t : SpecState} {branch : Label events}
    (wf : WellFormed s) (step : BridgeStep events s branch t) : WellFormed t :=
  wf.step step

/-- A fresh transaction is well formed: `new_tx`, or `new_transaction` with any input token
owners and signers, before any event. -/
theorem wellFormedInitial (s : SpecState) (start : Fresh s) : WellFormed s :=
  .initial start

/-- Every state the specification reaches from a fresh transaction is well formed, so the
`WellFormed` hypothesis of the refinement theorems holds for any state of a specification run.
`Reachable` contains the specification's reachable states and possibly more. -/
theorem wellFormedReachable (s : SpecState) (reachable : Reachable s) : WellFormed s :=
  reachable.wellFormed

/-- info: 'TraceRefinement.wellFormedReachable' depends on axioms: [propext, Classical.choice, Quot.sound] -/
#guard_msgs in
#print axioms wellFormedReachable

/-- The entry conditions hold together at a state of a specification run. The witness state is
what `begin_execution`, `enter_call` and `push_effect_handler_frame` produce from `new_tx`: the
entry script is running under the entry frame, with one visible scope and no registered effects.
It is reachable, a supported opcode is allowed in it, and it is represented on total memory:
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

/-- info: 'TraceRefinement.wellFormedPreserved' depends on axioms: [propext, Classical.choice, Quot.sound] -/
#guard_msgs in
#print axioms wellFormedPreserved

end TraceRefinement
