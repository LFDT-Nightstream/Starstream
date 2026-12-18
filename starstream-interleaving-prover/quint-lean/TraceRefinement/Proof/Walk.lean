import TraceRefinement.Proof.Output
import TraceRefinement.Proof.BeginExecution
import TraceRefinement.Proof.Storage
import TraceRefinement.Proof.Guest
import TraceRefinement.Proof.Dispatch
import TraceRefinement.Proof.Resume
import TraceRefinement.Proof.Return
import TraceRefinement.Proof.Construct
import TraceRefinement.Proof.Attach
import TraceRefinement.Proof.Registration
import TraceRefinement.Proof.MethodCall
import TraceRefinement.Proof.Coordinator
import TraceRefinement.Proof.EnterCall

/-! The dispatch over all supported opcodes and the induction over rows. -/

open Veil StarstreamCircuit lean_bridge
open ProtogaLattice.Protocols.Memory.MemoryTrace (MemoryState Replay)
open CircuitRow (word)
open SignerROM (assertSignedBySelector requestedSigner)
open SignerBridge (Preloaded signerMember)
open PGLApplication (F)
open PopEffectHandlerFrame (popEffectHandlerFrameSelector effectDepthBefore effectDepthAfter)

namespace TraceRefinement.Proof

set_option maxRecDepth 8192

private theorem advanceCovered {events : EventSet} {w m f s} (op : ExecutionRows.Opcode)
    (sel : ExecutionRows.Selected op w)
    (satisfied : circuit.Sat w) (replay : Replay m (circuit.events w) f)
    (rep : Represents (registers (circuit.stateIn w)) m s) (wf : WellFormed s) (available : RowAvailable events w)
    (ids : TransactionIds w)
    (member : circuit.env w assertSignedBySelector = 1 → requestedSigner w ∈ s.state.tx_signers) :
    ∃ t, MatchingStep events w s t ∧ Represents (registers (circuit.stateOut w)) f t ∧ t.state.tx_signers = s.state.tx_signers := by
  cases op with
  | assertSignedBy => exact advance (op := .assertSignedBy) sel satisfied replay rep wf available (fun _ => member sel.active)
  | enterCall => exact advanceEnterCall sel satisfied replay rep wf available
  | enterAttach => exact advanceEnterAttach sel satisfied replay rep wf available
  | yieldBegin => exact advanceRegistration (Or.inl rfl) sel satisfied replay rep wf available
  | skipConsumed => exact advanceOutput (by decide) sel satisfied replay rep wf available ids.owner
  | readAbi => exact advanceOutput (by decide) sel satisfied replay rep wf available ids.owner
  | finishTransaction => exact advanceOutput (by decide) sel satisfied replay rep wf available ids.owner
  | finalizeCoordinator => exact advanceOutput (by decide) sel satisfied replay rep wf available ids.owner
  | getTokenStorage => exact advanceOutput (by decide) sel satisfied replay rep wf available ids.owner
  | getStorage => exact advanceOutput (by decide) sel satisfied replay rep wf available ids.owner
  | beginExecution => exact advanceBeginExecution sel satisfied replay rep wf available (ids.entry sel.active)
  | setStorage => exact advanceStorage sel satisfied replay rep wf available
  | preloadMethod => exact advancePreloadMethod sel satisfied replay rep wf available
  | registerMethod => exact advanceRegistration (Or.inr rfl) sel satisfied replay rep wf available
  | attach => exact advanceAttach sel satisfied replay rep available
  | callCoordinator => exact advanceCallCoordinator sel satisfied replay rep available
  | callMethod => exact advanceCallMethod sel satisfied replay rep wf available
  | hasMethod => exact advance (op := .hasMethod) sel satisfied replay rep wf available (by simp)
  | upcast => exact advance (op := .upcast) sel satisfied replay rep wf available (by simp)
  | popEffectHandlerFrame => exact advance (op := .popEffectHandlerFrame) sel satisfied replay rep wf available (by simp)
  | pushEffectHandlerFrame => exact advance (op := .pushEffectHandlerFrame) sel satisfied replay rep wf available (by simp)
  | addEffectHandler => exact advance (op := .addEffectHandler) sel satisfied replay rep wf available (by simp)
  | skipEffectHandler => exact advanceSearch (Or.inl rfl) sel satisfied replay rep wf available
  | enterEffectHandler => exact advanceSearch (Or.inr rfl) sel satisfied replay rep wf available
  | raiseEffect => exact advanceRaise sel satisfied replay rep available
  | exitEffectHandler => exact advanceExit sel satisfied replay rep available
  | resumeEffect => exact advanceResume sel satisfied replay rep wf available
  | receiveCallResult => exact advanceReceive (Or.inl rfl) sel satisfied replay rep wf available
  | receiveNewResourceHandle => exact advanceReceive (Or.inr rfl) sel satisfied replay rep wf available
  | returnCall => exact advanceReturn sel satisfied replay rep wf available
  | mint => exact advanceConstructor true sel satisfied replay rep available
  | enterMint => exact advanceEnterConstructor true sel satisfied replay rep available
  | newUtxo => exact advanceConstructor false sel satisfied replay rep available
  | enterConstructor => exact advanceEnterConstructor false sel satisfied replay rep available

theorem walk {events : EventSet} (rows : List circuit.Assignment)
    {input output : List F} {m final : MemoryState} {s : SpecState}
    (firstRow : rows.head?.map circuit.stateIn = some input)
    (lastRow : rows.getLast?.map circuit.stateOut = some output)
    (chain : rows.IsChain (fun a b => circuit.stateOut a = circuit.stateIn b))
    (replay : Replay m (rows.flatMap circuit.events) final)
    (satisfied : ∀ w ∈ rows, circuit.Sat w)
    (supported : ∀ w ∈ rows, Supported w)
    (ids : ValidTransactionIds rows)
    (available : ∀ w ∈ rows, RowAvailable events w)
    (members : ∀ w ∈ rows, circuit.env w assertSignedBySelector = 1 → requestedSigner w ∈ s.state.tx_signers)
    (rep : Represents (registers input) m s) (wf : WellFormed s) :
    ∃ t, Steps (MatchingStep events) s rows t ∧ Represents (registers output) final t ∧ WellFormed t ∧
      t.state.tx_signers = s.state.tx_signers := by
  induction rows generalizing input m s with
  | nil => simp at firstRow
  | cons w ws ih =>
    simp only [List.head?_cons, Option.map_some, Option.some.injEq] at firstRow
    subst input
    obtain ⟨op, active⟩ := supported w List.mem_cons_self
    have satRow := satisfied w List.mem_cons_self
    have sel := ExecutionRows.selectedOfActive (op := op) satRow active
    obtain ⟨mid, replayRow, replayTail⟩ := BoundaryReplay.split (xs := circuit.events w) replay
    obtain ⟨t, step, repOut, signers⟩ := advanceCovered op sel satRow replayRow rep wf (available w List.mem_cons_self)
      (ids w List.mem_cons_self) (members w List.mem_cons_self)
    have wfOut : WellFormed t := by
      obtain ⟨branch, taken⟩ := step.2.2
      exact wf.step taken
    cases ws with
    | nil =>
      simp at lastRow
      subst output
      cases replayTail
      exact ⟨t, .cons step (.nil t), repOut, wfOut, signers⟩
    | cons next tail =>
      have link : circuit.stateOut w = circuit.stateIn next := (List.isChain_cons_cons.mp chain).1
      obtain ⟨u, steps, finalRep, finalWf, finalSigners⟩ := ih (input := circuit.stateIn next) rfl
        (by simpa using lastRow) (List.isChain_cons_cons.mp chain).2 replayTail
        (fun z hz => satisfied z (List.mem_cons_of_mem _ hz))
        (fun z hz => supported z (List.mem_cons_of_mem _ hz))
        (fun z hz => ids z (List.mem_cons_of_mem _ hz))
        (fun z hz => available z (List.mem_cons_of_mem _ hz))
        (fun z hz active => signers ▸ members z (List.mem_cons_of_mem _ hz) active) (link ▸ repOut) wfOut
      exact ⟨u, .cons step steps, finalRep, finalWf, finalSigners.trans signers⟩

end TraceRefinement.Proof
