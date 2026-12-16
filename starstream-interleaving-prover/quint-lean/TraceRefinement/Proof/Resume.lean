import TraceRefinement.Proof.Basic
import TraceRefinement.Circuit.EffectMemory
import TraceRefinement.Circuit.FrameMemory

/-! Results on their way back: the handler exit that restores the raiser's effect context and
hands over the result, the resume that pops the effect frame, and the caller receiving a call
result. -/

open Veil StarstreamCircuit lean_bridge
open ProtogaLattice.Protocols.Memory.MemoryTrace (MemoryState Replay)
open CircuitRow (word)
open PGLApplication (F)

namespace TraceRefinement.Proof

set_option maxRecDepth 8192

private theorem exitAllowed {s : SpecState} (running : s.state.tx_phase = .Running)
    (nonempty : 0 < Quint.List.length s.state.call_stack) (turn : s.state.curr ≠ .Coord 0)
    (nonToken : ∀ i, s.state.curr ≠ .Token i)
    (phase : s.state.curr_cid_phase = .EffectHandlerExecuting) : Allowed s .ExitEffectHandler := by
  cases hc : s.state.curr <;> simp_all [Allowed, action_allowed, FieldRepresentation.get, getFrom]

private theorem resumeAllowed {s : SpecState} (running : s.state.tx_phase = .Running)
    (nonempty : 0 < Quint.List.length s.state.call_stack) (turn : s.state.curr ≠ .Coord 0)
    (nonToken : ∀ i, s.state.curr ≠ .Token i)
    (phase : s.state.curr_cid_phase = .EffectResumePending) : Allowed s .ResumeEffect := by
  cases hc : s.state.curr <;> simp_all [Allowed, action_allowed, FieldRepresentation.get, getFrom]

/-- The result leaves the row in the pending-value registers. -/
theorem resultHandedOver {op w} (which : op = .exitEffectHandler ∨ op = .returnCall)
    (sel : ExecutionRows.Selected op w) (satisfied : circuit.Sat w) :
    EffectOperands.result w = (rowRegisters w "_AFTER").pending.map EffectOperands.centered := by
  change _ = ((List.range 4).map fun i => word w (CircuitRow.column "COL_PENDING_VALUE_AFTER" i)).map EffectOperands.centered
  rw [List.map_map]
  apply List.map_congr_left
  intro i hi
  exact congrArg EffectOperands.centered (ExecutionRows.exitResult which sel satisfied ⟨i, List.mem_range.mp hi⟩).symm

/-- A receiver reports the result it finds in the pending-value registers. -/
private theorem resultTaken {op w} (receives : op.receives = true) (sel : ExecutionRows.Selected op w)
    (satisfied : circuit.Sat w) :
    (rowRegisters w "_BEFORE").pending.map EffectOperands.centered = EffectOperands.result w := by
  change ((List.range 4).map fun i => word w (CircuitRow.column "COL_PENDING_VALUE_BEFORE" i)).map EffectOperands.centered = _
  rw [List.map_map]
  apply List.map_congr_left
  intro i hi
  exact congrArg EffectOperands.centered (ExecutionRows.receiveResult receives sel satisfied ⟨i, List.mem_range.mp hi⟩).symm

/-- Exit restores the effect context the frame saved and records the handler's result. -/
theorem advanceExit {events : EventSet} {w m f s} (sel : ExecutionRows.Selected .exitEffectHandler w)
    (satisfied : circuit.Sat w) (replay : Replay m (circuit.events w) f)
    (rep : Represents (registers (circuit.stateIn w)) m s) (available : RowAvailable events w) :
    ∃ t, MatchingStep events w s t ∧ Represents (registers (circuit.stateOut w)) f t ∧ t.state.tx_signers = s.state.tx_signers := by
  obtain ⟨tx, curr, phase, stack, head, depth, arenaLength, parentMap, ctx, frames, _, nextUtxo, _⟩ := rep
  rw [registersIn] at tx curr phase stack head depth arenaLength ctx nextUtxo
  replace ctx : DispatchContext (EffectDictionary.length w) m s := ctx
  have methods := EffectDictionary.lengthPreserved satisfied
  have running := ExecutionRows.rowRunning sel satisfied
  have ht := running.2.trans (running.1.symm.trans tx)
  have txPhase : s.state.tx_phase = .Running := by
    have eq := running.1.symm.trans tx
    revert eq; cases s.state.tx_phase <;> decide
  have facts := ExecutionRows.exitScope sel satisfied
  have executing : s.state.curr_cid_phase = .EffectHandlerExecuting := by
    have eq := (congrArg (fun x : F => (x.val : Int)) facts.1).symm.trans phase
    revert eq; cases s.state.curr_cid_phase <;> decide
  have nonToken (i : Int) (hc : s.state.curr = .Token i) : False := by
    rw [hc] at curr
    exact ExecutionRows.eventOwnerNotToken (Or.inr (Or.inr (Or.inl rfl))) sel satisfied i curr
  have nonempty : 0 < Quint.List.length s.state.call_stack := stack ▸ ExecutionRows.rowStackPositive sel satisfied
  have len : 0 < s.state.call_stack.length := by simpa [Quint.List.length] using nonempty
  have allowed := exitAllowed txPhase nonempty (runningOfCode curr (ExecutionRows.rowCoroutinePositive sel satisfied)) nonToken executing
  -- The frame memories at the top of the stack describe the Quint frame.
  have frameAddr := ExecutionRows.readFrameAddress rfl sel satisfied
  change word w FrameMemory.frame = word w (CircuitRow.column "COL_CALL_SP_BEFORE") - 1 at frameAddr
  change word w (CircuitRow.column "COL_CALL_SP_BEFORE") = (s.state.call_stack.length : Int) at stack
  rw [stack] at frameAddr
  obtain ⟨readEffect, readHead, readDepth⟩ := FrameMemory.exitReads sel satisfied replay
  rw [frameAddr] at readEffect readHead readDepth
  have cells := frames.top len
  have flag : word w FrameMemory.isEffect = 1 :=
    congrArg (fun x : F => (x.val : Int)) (ExecutionRows.effectFrame (Or.inr (Or.inl rfl)) sel satisfied)
  have kind := (cells.isEffect _ readEffect).mp flag
  have balanced : s.state.effect_local_depth = 0 :=
    depth.symm.trans (congrArg (fun x : F => (x.val : Int)) facts.2.2.1)
  have parents := BoundaryReplay.parentUnwritten sel (by decide) replay
  obtain ⟨name, dict, tables, _⟩ := ctx
  refine ⟨afterExit s (EffectOperands.result w), matchingStepOfBranch .exitEffectHandler sel.active rfl
    (exitStep s _ allowed (EffectOperands.validResult w) kind balanced (available _ sel.active)), ?_, rfl⟩
  constructor <;> try first | rw [registersOut] | rw [parents]
  · exact ht
  · exact (ExecutionRows.rowCurrPreserved (by decide) sel satisfied).trans curr
  · exact congrArg (fun x : F => (x.val : Int)) facts.2.1
  · change word w (CircuitRow.column "COL_CALL_SP_AFTER") = Quint.List.length (afterExit s _).state.call_stack
    rw [stackAfterExit]
    simpa [Quint.List.length] using (ExecutionRows.stackStable (by decide) sel satisfied).trans stack
  · exact facts.2.2.2.1.trans (cells.savedHead _ readHead)
  · exact facts.2.2.2.2.trans (cells.savedDepth _ readDepth)
  · exact (ExecutionRows.arenaStable (by decide) sel satisfied).trans arenaLength
  · exact parentMap
  · exact .cast methods ⟨name, EffectDictionary.keep replay dict, tablesKeep (by decide) (by decide) sel replay tables,
      fun h => by cases h⟩
  · rw [stackAfterExit]
    exact (frames.keep (FrameMemory.stable (by decide) sel satisfied replay)).result _
  · intro _
    rw [lastAfterExit s _ len]
    exact resultHandedOver (Or.inl rfl) sel satisfied
  · exact (ExecutionRows.nextUtxoStable (by decide) sel satisfied).trans nextUtxo
  · exact fun h => by cases h

/-- Resume pops the effect frame, returning to its caller in the phase the frame saved. -/
theorem advanceResume {events : EventSet} {w m f s} (sel : ExecutionRows.Selected .resumeEffect w)
    (satisfied : circuit.Sat w) (replay : Replay m (circuit.events w) f)
    (rep : Represents (registers (circuit.stateIn w)) m s) (wf : WellFormed s) (available : RowAvailable events w) :
    ∃ t, MatchingStep events w s t ∧ Represents (registers (circuit.stateOut w)) f t ∧ t.state.tx_signers = s.state.tx_signers := by
  obtain ⟨tx, curr, phase, stack, head, depth, arenaLength, parentMap, ctx, frames, resume, nextUtxo, _⟩ := rep
  have token := wf.token
  have raised := wf.saved
  rw [registersIn] at tx curr phase stack head depth arenaLength ctx resume nextUtxo
  replace ctx : DispatchContext (EffectDictionary.length w) m s := ctx
  have methods := EffectDictionary.lengthPreserved satisfied
  have running := ExecutionRows.rowRunning sel satisfied
  have ht := running.2.trans (running.1.symm.trans tx)
  have txPhase : s.state.tx_phase = .Running := by
    have eq := running.1.symm.trans tx
    revert eq; cases s.state.tx_phase <;> decide
  have facts := ExecutionRows.receiveFrame rfl sel satisfied
  have pending : s.state.curr_cid_phase = .EffectResumePending := by
    have eq := (congrArg (fun x : F => (x.val : Int)) (ExecutionRows.resumePhase sel satisfied)).symm.trans phase
    revert eq; cases s.state.curr_cid_phase <;> decide
  have expected := resume (Or.inl pending)
  have nonempty : 0 < Quint.List.length s.state.call_stack := stack ▸ ExecutionRows.rowStackPositive sel satisfied
  have len : 0 < s.state.call_stack.length := by simpa [Quint.List.length] using nonempty
  have frameAddr := ExecutionRows.readFrameAddress rfl sel satisfied
  change word w FrameMemory.frame = word w (CircuitRow.column "COL_CALL_SP_BEFORE") - 1 at frameAddr
  change word w (CircuitRow.column "COL_CALL_SP_BEFORE") = (s.state.call_stack.length : Int) at stack
  rw [stack] at frameAddr
  obtain ⟨readCaller, readEffect, readPhase⟩ := FrameMemory.resumeReads sel satisfied replay
  rw [frameAddr] at readCaller readEffect readPhase
  have cells := frames.top len
  have flag : word w FrameMemory.isEffect = 1 :=
    congrArg (fun x : F => (x.val : Int)) (ExecutionRows.effectFrame (Or.inr (Or.inr rfl)) sel satisfied)
  have kind := (cells.isEffect _ readEffect).mp flag
  have resting := raised.resting len
  have allowed := resumeAllowed txPhase nonempty (runningOfCode curr (ExecutionRows.rowCoroutinePositive sel satisfied)) (fun i hi => (token i hi).2 pending) pending
  have parents := BoundaryReplay.parentUnwritten sel (by decide) replay
  obtain ⟨name, dict, tables, _⟩ := ctx
  refine ⟨afterResume s (EffectOperands.result w), matchingStepOfBranch .resumeEffect sel.active rfl
    (resumeStep s _ allowed (EffectOperands.validResult w) kind (expected.trans (resultTaken rfl sel satisfied))
      (available _ sel.active)), ?_, rfl⟩
  constructor <;> try first | rw [registersOut] | rw [parents]
  · exact ht
  · exact (ExecutionRows.transferTarget (Or.inr (Or.inr (Or.inl rfl))) sel satisfied).trans (cells.caller _ readCaller)
  · exact facts.1.trans (cells.savedPhase _ readPhase)
  · change word w (CircuitRow.column "COL_CALL_SP_AFTER") = Quint.List.length (afterResume s _).state.call_stack
    rw [stackAfterResume, ExecutionRows.receiveStack rfl sel satisfied, stack]
    simp [Quint.List.length, List.length_take]
    omega
  · exact facts.2.1.trans head
  · exact facts.2.2.trans depth
  · exact (ExecutionRows.arenaStable (by decide) sel satisfied).trans arenaLength
  · exact parentMap
  · exact .cast methods ⟨name, EffectDictionary.keep replay dict, tablesKeep (by decide) (by decide) sel replay tables,
      fun h => (resting.1 h).elim⟩
  · rw [stackAfterResume]
    exact (frames.keep (FrameMemory.stable (by decide) sel satisfied replay)).pop _
  · exact fun h => h.elim (fun h => (resting.2.1 h).elim) (fun h => (resting.2.2.1 h).elim)
  · exact (ExecutionRows.nextUtxoStable (by decide) sel satisfied).trans nextUtxo
  · exact fun h => ((raised.entered len).1 h).elim

private theorem receiveAllowed {s : SpecState} (running : s.state.tx_phase = .Running)
    (nonempty : 0 < Quint.List.length s.state.call_stack) (turn : s.state.curr ≠ .Coord 0)
    (nonToken : ∀ i, s.state.curr ≠ .Token i)
    (phase : s.state.curr_cid_phase = .CallResultPending) : Allowed s .ReceiveCallResult := by
  cases hc : s.state.curr <;> simp_all [Allowed, action_allowed, FieldRepresentation.get, getFrom]

/-- The caller receives the result its callee returned and pops the call frame, continuing in
the phase the frame saved. -/
theorem advanceReceive {events : EventSet} {w m f s} (sel : ExecutionRows.Selected .receiveCallResult w)
    (satisfied : circuit.Sat w) (replay : Replay m (circuit.events w) f)
    (rep : Represents (registers (circuit.stateIn w)) m s) (wf : WellFormed s) (available : RowAvailable events w) :
    ∃ t, MatchingStep events w s t ∧ Represents (registers (circuit.stateOut w)) f t ∧ t.state.tx_signers = s.state.tx_signers := by
  obtain ⟨tx, curr, phase, stack, head, depth, arenaLength, parentMap, ctx, frames, result, nextUtxo, _⟩ := rep
  have saved := wf.saved
  rw [registersIn] at tx curr phase stack head depth arenaLength ctx result nextUtxo
  replace ctx : DispatchContext (EffectDictionary.length w) m s := ctx
  have methods := EffectDictionary.lengthPreserved satisfied
  have running := ExecutionRows.rowRunning sel satisfied
  have ht := running.2.trans (running.1.symm.trans tx)
  have txPhase : s.state.tx_phase = .Running := by
    have eq := running.1.symm.trans tx
    revert eq; cases s.state.tx_phase <;> decide
  have facts := ExecutionRows.receiveFrame rfl sel satisfied
  obtain ⟨phaseIn, target⟩ := ExecutionRows.receivePhase sel satisfied
  have pending : s.state.curr_cid_phase = .CallResultPending := by
    have eq := (congrArg (fun x : F => (x.val : Int)) phaseIn).symm.trans phase
    revert eq; cases s.state.curr_cid_phase <;> decide
  have expected := result (Or.inr pending)
  have nonToken (i : Int) (hc : s.state.curr = .Token i) : False := by
    rw [hc] at curr
    exact ExecutionRows.eventOwnerNotToken (Or.inr (Or.inr (Or.inr rfl))) sel satisfied i curr
  have nonempty : 0 < Quint.List.length s.state.call_stack := stack ▸ ExecutionRows.rowStackPositive sel satisfied
  have len : 0 < s.state.call_stack.length := by simpa [Quint.List.length] using nonempty
  have frameAddr := ExecutionRows.readFrameAddress rfl sel satisfied
  change word w FrameMemory.frame = word w (CircuitRow.column "COL_CALL_SP_BEFORE") - 1 at frameAddr
  change word w (CircuitRow.column "COL_CALL_SP_BEFORE") = (s.state.call_stack.length : Int) at stack
  rw [stack] at frameAddr
  obtain ⟨readCaller, readPhase⟩ := FrameMemory.receiveReads sel satisfied replay
  rw [frameAddr] at readCaller readPhase
  have cells := frames.top len
  -- The frame was waiting for the coroutine that now has the turn.
  have caller : («utils::last» s.state.call_stack).caller = s.state.curr :=
    coroutineCode_injective ((cells.caller _ readCaller).symm.trans (target.trans curr))
  have resting := saved.resting len
  have allowed := receiveAllowed txPhase nonempty (runningOfCode curr (ExecutionRows.rowCoroutinePositive sel satisfied)) nonToken pending
  have parents := BoundaryReplay.parentUnwritten sel (by decide) replay
  obtain ⟨name, dict, tables, _⟩ := ctx
  refine ⟨afterReceive s (EffectOperands.result w), matchingStepOfBranch .receiveCallResult sel.active rfl
    (receiveStep s _ allowed (EffectOperands.validResult w) caller (expected.trans (resultTaken rfl sel satisfied))
      (available _ sel.active)), ?_, rfl⟩
  constructor <;> try first | rw [registersOut] | rw [parents]
  · exact ht
  · exact (ExecutionRows.rowCurrPreserved (by decide) sel satisfied).trans (curr.trans (congrArg coroutineCode caller.symm))
  · exact facts.1.trans (cells.savedPhase _ readPhase)
  · change word w (CircuitRow.column "COL_CALL_SP_AFTER") = Quint.List.length (afterReceive s _).state.call_stack
    rw [stackAfterReceive, ExecutionRows.receiveStack rfl sel satisfied, stack]
    simp [Quint.List.length, List.length_take]
    omega
  · exact facts.2.1.trans head
  · exact facts.2.2.trans depth
  · exact (ExecutionRows.arenaStable (by decide) sel satisfied).trans arenaLength
  · exact parentMap
  · exact .cast methods ⟨name, EffectDictionary.keep replay dict, tablesKeep (by decide) (by decide) sel replay tables,
      fun h => (resting.1 h).elim⟩
  · rw [stackAfterReceive]
    exact (frames.keep (FrameMemory.stable (by decide) sel satisfied replay)).pop _
  · exact fun h => h.elim (fun h => (resting.2.1 h).elim) (fun h => (resting.2.2.1 h).elim)
  · exact (ExecutionRows.nextUtxoStable (by decide) sel satisfied).trans nextUtxo
  · exact fun h => ((saved.entered len).1 h).elim

end TraceRefinement.Proof
