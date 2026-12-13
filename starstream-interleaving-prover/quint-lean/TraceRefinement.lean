import TraceRefinement.Proof.Walk
import TraceRefinement.Proof.BranchEvent
import TraceRefinement.Proof.Witness

/-! The public theorems. Their statements use only `TraceRefinement/Statement.lean`;
the proofs live under `TraceRefinement/Proof/`. -/

open Veil StarstreamCircuit lean_bridge
open NightstreamFPrime.Spec.Nebula.MemoryTrace (MemoryState Replay)
open CircuitRow (word)
open SignerROM (assertSignedBySelector requestedSigner)
open SignerBridge (Preloaded signerMember)
open NightstreamFPrime.Spec (F)
open PopEffectHandlerFrame (popEffectHandlerFrameSelector effectDepthBefore effectDepthAfter)

namespace TraceRefinement

/-- Forward simulation for any supported sequence of signer and effect rows, from a represented
input and transaction signer preload to a represented output. The caller supplies
neither abstract intermediate states nor per-row semantic guards. -/
theorem traceRefinement {input output initial final rows} (s : SpecState)
    (run : circuit.ValidRun input output initial final rows)
    (preload : Preloaded initial s.state.tx_signers)
    (rep : Represents (registers input) initial s) (wf : WellFormed s)
    (supported : ∀ w ∈ rows, Supported w) :
    ∃ t, Steps (MatchingStep (traceEvents rows)) s rows t ∧ Represents (registers output) final t ∧ WellFormed t ∧
      Preloaded final t.state.tx_signers := by
  obtain ⟨t, steps, boundary, wfOut, sameSigners⟩ := Proof.walk rows run.1 run.2.1 run.2.2.2.1 (BoundaryReplay.replayRows.mpr run.2.2.2.2)
    (fun w hw => (run.2.2.1 w hw).1) supported
    (fun _ hw => Proof.traceEvents_available hw) (fun _ hw active => signerMember run hw active preload) rep wf
  exact ⟨t, steps, boundary, wfOut, sameSigners ▸ SignerBridge.preloadPreserved (BoundaryReplay.replayRows.mpr run.2.2.2.2) preload⟩

/-- A supported segment may be surrounded by arbitrary opcodes. Its memory
boundaries are obtained from replay of the full run. -/
theorem segmentRefinement {input output initial final} (prior : List circuit.Assignment)
    (w : circuit.Assignment) (tail later : List circuit.Assignment)
    (run : circuit.ValidRun input output initial final (prior ++ (w :: tail) ++ later))
    (supported : ∀ row ∈ w :: tail, Supported row) :
    ∃ m f, Replay initial (prior.flatMap circuit.events) m ∧ Replay f (later.flatMap circuit.events) final ∧
      ∀ (s : SpecState), Preloaded initial s.state.tx_signers → Represents (registers (circuit.stateIn w)) m s → WellFormed s →
        ∃ t, Steps (MatchingStep (traceEvents (w :: tail))) s (w :: tail) t ∧
          Represents (registers (circuit.stateOut ((w :: tail).getLast (by simp)))) f t ∧ WellFormed t ∧
          Preloaded f t.state.tx_signers := by
  obtain ⟨m, f, before, segment, after⟩ := BoundaryReplay.slice prior w tail later run
  exact ⟨m, f, before, after, fun s preload rep wf =>
    traceRefinement s segment (SignerBridge.preloadPreserved before preload) rep wf supported⟩

/-- Any step of the imported system records the event it consumed: the new `last_event` is drawn
from `events` and has the constructor of the branch taken. `eventSystem` relies on this to label
a step by `last_event` without naming the branch. -/
theorem branchRecordsEvent {events : EventSet} {s t : SpecState} {branch : Label events}
    (step : BridgeStep events s branch t) : t.last_event ∈ events ∧ Takes branch t.last_event :=
  Proof.branchRecordsEvent step

/-- Every step of the imported system keeps the Quint state well formed, whatever circuit it is
compared with. The refinement theorems assume `WellFormed` only of the state a segment starts in. -/
theorem wellFormedPreserved {events : EventSet} {s t : SpecState} {branch : Label events}
    (wf : WellFormed s) (step : BridgeStep events s branch t) : WellFormed t :=
  wf.step step

/-- The state the imported system starts in is well formed. -/
theorem wellFormedInitial (s : SpecState) (start : s.state = «starstream::new_tx») : WellFormed s :=
  .initial start

/-- The entry relation is satisfiable on total memory. Every RAM cell is readable and zero,
and the method ROM is padded with zero entries beyond its two slots, as under Nightstream's
`Binding.Initial`. One scope is allocated and visible, with an empty set of registered effects. -/
theorem representsZeroInitialized : Represents (registers witnessCarried) witnessMemory witnessState :=
  Proof.representsZeroInitialized

theorem wellFormedZeroInitialized : WellFormed witnessState :=
  Proof.witnessWellFormed

/-- info: 'TraceRefinement.representsZeroInitialized' depends on axioms: [propext, Classical.choice, Quot.sound] -/
#guard_msgs in
#print axioms representsZeroInitialized

/-- info: 'TraceRefinement.segmentRefinement' depends on axioms: [propext, Classical.choice, Quot.sound] -/
#guard_msgs in
#print axioms segmentRefinement

/-- info: 'TraceRefinement.wellFormedPreserved' depends on axioms: [propext, Classical.choice, Quot.sound] -/
#guard_msgs in
#print axioms wellFormedPreserved

end TraceRefinement
