import TraceRefinement.Circuit.Padding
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

/-! Dispatch over the exported selectors and induction over rows, including padding. -/

open Veil StarstreamCircuit lean_bridge
open ProtogaLattice.Protocols.Memory.MemoryTrace (MemoryState Replay)
open CircuitRow (word)
open SignerROM (assertSignedBySelector requestedSigner)
open SignerBridge (Preloaded signerMember)
open PGLApplication (F)
open PopEffectHandlerFrame (popEffectHandlerFrameSelector effectDepthBefore effectDepthAfter)

namespace TraceRefinement.Proof

set_option maxRecDepth 8192

private theorem advanceEvent {events : EventSet} {w m f s} (op : ExecutionRows.Opcode)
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

private theorem appendSteps {step s t u xs ys}
    (left : Steps step s xs t) (right : Steps step t ys u) : Steps step s (xs ++ ys) u := by
  induction left with
  | nil => exact right
  | cons one _ ih => exact .cons one (ih right)

/-- Exhaust the exported selector list. A new selector must be accounted
for here even if the Quint event decoder has not yet been updated. -/
private theorem advanceRow {events : EventSet} {w m f s}
    (satisfied : circuit.Sat w) (replay : Replay m (circuit.events w) f)
    (rep : Represents (registers (circuit.stateIn w)) m s) (wf : WellFormed s)
    (available : ∀ v ∈ eventRows [w], RowAvailable events v) (ids : TransactionIds w)
    (member : circuit.env w assertSignedBySelector = 1 → requestedSigner w ∈ s.state.tx_signers) :
    ∃ t, Steps (MatchingStep events) s (eventRows [w]) t ∧ Represents (registers (circuit.stateOut w)) f t ∧
      WellFormed t ∧ t.state.tx_signers = s.state.tx_signers := by
  have covered : ∀ c ∈ ExecutionRows.selectors, c = ExecutionRows.paddingSelector ∨
      c ∈ ExecutionRows.eventOpcodes.map ExecutionRows.Opcode.selector := by decide
  obtain ⟨c, mem, selected⟩ := ExecutionRows.oneHot satisfied
  by_cases pad : c = ExecutionRows.paddingSelector
  · subst c
    have on : circuit.env w ExecutionRows.paddingSelector = 1 := by simpa using selected _ mem
    rw [Padding.carried selected satisfied, Padding.memory selected satisfied replay]
    exact ⟨s, by simp [eventRows, on]; exact .nil s, rep, wf, rfl⟩
  · have off : circuit.env w ExecutionRows.paddingSelector = 0 := by
      rw [selected _ (by decide), ite_eq_right (Ne.symm pad)]
    have row : eventRows [w] = [w] := by simp [eventRows, off]
    obtain ⟨op, _, rfl⟩ := List.mem_map.mp ((covered c mem).resolve_left pad)
    obtain ⟨t, step, repOut, signers⟩ := advanceEvent op selected satisfied replay rep wf
      (available w (by rw [row]; exact List.mem_cons_self)) ids member
    obtain ⟨branch, taken⟩ := step.2.2
    rw [row]
    exact ⟨t, .cons step (.nil t), repOut, wf.step taken, signers⟩

theorem walk {events : EventSet} (rows : List circuit.Assignment)
    {input output : List F} {m final : MemoryState} {s : SpecState}
    (firstRow : rows.head?.map circuit.stateIn = some input)
    (lastRow : rows.getLast?.map circuit.stateOut = some output)
    (chain : rows.IsChain (fun a b => circuit.stateOut a = circuit.stateIn b))
    (replay : Replay m (rows.flatMap circuit.events) final)
    (satisfied : ∀ w ∈ rows, circuit.Sat w)
    (ids : ValidTransactionIds rows)
    (available : ∀ w ∈ eventRows rows, RowAvailable events w)
    (members : ∀ w ∈ rows, circuit.env w assertSignedBySelector = 1 → requestedSigner w ∈ s.state.tx_signers)
    (rep : Represents (registers input) m s) (wf : WellFormed s) :
    ∃ t, Steps (MatchingStep events) s (eventRows rows) t ∧ Represents (registers output) final t ∧ WellFormed t ∧
      t.state.tx_signers = s.state.tx_signers := by
  induction rows generalizing input m s with
  | nil => simp at firstRow
  | cons w ws ih =>
    simp only [List.head?_cons, Option.map_some, Option.some.injEq] at firstRow
    subst input
    have split : eventRows (w :: ws) = eventRows [w] ++ eventRows ws :=
      List.filter_append [w] ws
    rw [split] at available ⊢
    obtain ⟨mid, replayRow, replayTail⟩ := BoundaryReplay.split (xs := circuit.events w) replay
    obtain ⟨t, steps, repOut, wfOut, signers⟩ := advanceRow (satisfied w List.mem_cons_self) replayRow rep wf
      (fun z hz => available z (List.mem_append_left _ hz)) (ids w List.mem_cons_self) (members w List.mem_cons_self)
    cases ws with
    | nil =>
      simp at lastRow
      subst output
      cases replayTail
      exact ⟨t, appendSteps steps (.nil t), repOut, wfOut, signers⟩
    | cons next tail =>
      have link : circuit.stateOut w = circuit.stateIn next := (List.isChain_cons_cons.mp chain).1
      obtain ⟨u, tailSteps, finalRep, finalWf, finalSigners⟩ := ih (input := circuit.stateIn next) rfl
        (by simpa using lastRow) (List.isChain_cons_cons.mp chain).2 replayTail
        (fun z hz => satisfied z (List.mem_cons_of_mem _ hz))
        (fun z hz => ids z (List.mem_cons_of_mem _ hz))
        (fun z hz => available z (List.mem_append_right _ hz))
        (fun z hz active => signers ▸ members z (List.mem_cons_of_mem _ hz) active) (link ▸ repOut) wfOut
      exact ⟨u, appendSteps steps tailSteps, finalRep, finalWf, finalSigners.trans signers⟩

end TraceRefinement.Proof
