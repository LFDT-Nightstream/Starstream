import TraceRefinement.Proof.Basic
import TraceRefinement.Circuit.EffectMemory
import TraceRefinement.Circuit.FrameMemory

/-! Results on their way back: the handler exit that restores the raiser's effect context and
hands over the result, the resume that pops the effect frame, and the caller receiving a call
result or a new resource handle. -/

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
    Operands.result w = (rowRegisters w "_AFTER").pending.map Operands.centered := by
  change _ = ((List.range 4).map fun i => word w (CircuitRow.column "COL_PENDING_VALUE_AFTER" i)).map Operands.centered
  rw [List.map_map]
  apply List.map_congr_left
  intro i hi
  exact congrArg Operands.centered (ExecutionRows.exitResult which sel satisfied ⟨i, List.mem_range.mp hi⟩).symm

/-- A receiver reports the result it finds in the pending-value registers. -/
private theorem resultTaken {op w} (receives : op.takesResult = true) (sel : ExecutionRows.Selected op w)
    (satisfied : circuit.Sat w) :
    (rowRegisters w "_BEFORE").pending.map Operands.centered = Operands.result w := by
  change ((List.range 4).map fun i => word w (CircuitRow.column "COL_PENDING_VALUE_BEFORE" i)).map Operands.centered = _
  rw [List.map_map]
  apply List.map_congr_left
  intro i hi
  exact congrArg Operands.centered (ExecutionRows.receiveResult receives sel satisfied ⟨i, List.mem_range.mp hi⟩).symm

/-- Exit restores the effect context the frame saved and records the handler's result. -/
theorem advanceExit {events : EventSet} {w m f s} (sel : ExecutionRows.Selected .exitEffectHandler w)
    (satisfied : circuit.Sat w) (replay : Replay m (circuit.events w) f)
    (rep : Represents (registers (circuit.stateIn w)) m s) (available : RowAvailable events w) :
    ∃ t, MatchingStep events w s t ∧ Represents (registers (circuit.stateOut w)) f t ∧ t.state.tx_signers = s.state.tx_signers := by
  obtain ⟨tx, curr, phase, stack, head, depth, arenaLength, parentMap, ctx, frames, _, nextCoord, nextUtxo, _, resources, counts, stamps, tokens, _, _, scan, ordinals⟩ := rep
  rw [registersIn] at tx curr phase stack head depth arenaLength ctx nextCoord nextUtxo resources stamps tokens
  replace ctx : DispatchContext (EffectDictionary.length w) m s := ctx
  have methods := EffectDictionary.lengthPreserved satisfied
  have running := ExecutionRows.rowRunning sel satisfied (by decide)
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
  have nonempty : 0 < Quint.List.length s.state.call_stack := stack ▸ ExecutionRows.rowStackPositive sel satisfied (by decide)
  have len : 0 < s.state.call_stack.length := by simpa [Quint.List.length] using nonempty
  have allowed := exitAllowed txPhase nonempty (runningOfCode curr (ExecutionRows.rowCoroutinePositive sel satisfied (by decide))) nonToken executing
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
  refine ⟨afterExit s (Operands.result w), matchingStepOfBranch .exitEffectHandler sel.active rfl
    (exitStep s _ allowed (Operands.validResult w) kind balanced (available _ sel.active)), ?_, rfl⟩
  constructor <;> try first | rw [registersOut] | rw [parents]
  case abiMethods => exact ordinals.keep (by decide) sel satisfied replay rfl
  case output => exact outputStable (by decide) sel satisfied scan rfl rfl rfl
  case lastInput => exact lastInputRunning running.2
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
  · exact (ExecutionRows.nextCoordStable (by decide) sel satisfied).trans nextCoord
  · exact (ExecutionRows.nextUtxoStable (by decide) sel satisfied).trans nextUtxo
  · exact fun h => by cases h
  · exact resources.keep (by decide) sel satisfied replay rfl rfl rfl
  · exact counts.keep (by decide) sel satisfied replay rfl rfl
  · exact stamps.keep (by decide) sel satisfied replay rfl rfl
  · exact tokens.keep (by decide) sel satisfied replay rfl rfl rfl
  · exact fun h => by cases h

/-- Resume pops the effect frame, returning to its caller in the phase the frame saved. -/
theorem advanceResume {events : EventSet} {w m f s} (sel : ExecutionRows.Selected .resumeEffect w)
    (satisfied : circuit.Sat w) (replay : Replay m (circuit.events w) f)
    (rep : Represents (registers (circuit.stateIn w)) m s) (wf : WellFormed s) (available : RowAvailable events w) :
    ∃ t, MatchingStep events w s t ∧ Represents (registers (circuit.stateOut w)) f t ∧ t.state.tx_signers = s.state.tx_signers := by
  obtain ⟨tx, curr, phase, stack, head, depth, arenaLength, parentMap, ctx, frames, resume, nextCoord, nextUtxo, _, resources, counts, stamps, tokens, _, _, scan, ordinals⟩ := rep
  have token := wf.token
  have raised := wf.saved
  rw [registersIn] at tx curr phase stack head depth arenaLength ctx resume nextCoord nextUtxo resources stamps tokens
  replace ctx : DispatchContext (EffectDictionary.length w) m s := ctx
  have methods := EffectDictionary.lengthPreserved satisfied
  have running := ExecutionRows.rowRunning sel satisfied (by decide)
  have ht := running.2.trans (running.1.symm.trans tx)
  have txPhase : s.state.tx_phase = .Running := by
    have eq := running.1.symm.trans tx
    revert eq; cases s.state.tx_phase <;> decide
  have facts := ExecutionRows.receiveFrame rfl sel satisfied
  have pending : s.state.curr_cid_phase = .EffectResumePending := by
    have eq := (congrArg (fun x : F => (x.val : Int)) (ExecutionRows.resumePhase sel satisfied)).symm.trans phase
    revert eq; cases s.state.curr_cid_phase <;> decide
  have expected := resume (Or.inl pending)
  have nonempty : 0 < Quint.List.length s.state.call_stack := stack ▸ ExecutionRows.rowStackPositive sel satisfied (by decide)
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
  have allowed := resumeAllowed txPhase nonempty (runningOfCode curr (ExecutionRows.rowCoroutinePositive sel satisfied (by decide))) (fun i hi => (token i hi).2 pending) pending
  have parents := BoundaryReplay.parentUnwritten sel (by decide) replay
  obtain ⟨name, dict, tables, _⟩ := ctx
  refine ⟨afterResume s (Operands.result w), matchingStepOfBranch .resumeEffect sel.active rfl
    (resumeStep s _ allowed (Operands.validResult w) kind (expected.trans (resultTaken rfl sel satisfied))
      (available _ sel.active)), ?_, rfl⟩
  constructor <;> try first | rw [registersOut] | rw [parents]
  case abiMethods => exact ordinals.keep (by decide) sel satisfied replay rfl
  case output => exact outputStable (by decide) sel satisfied scan rfl rfl rfl
  case lastInput => exact lastInputRunning running.2
  · exact ht
  · exact (ExecutionRows.transferTarget (by decide) sel satisfied).trans (cells.caller _ readCaller)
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
  · exact (ExecutionRows.nextCoordStable (by decide) sel satisfied).trans nextCoord
  · exact (ExecutionRows.nextUtxoStable (by decide) sel satisfied).trans nextUtxo
  · exact fun h => ((raised.entered len).1 h).elim
  · exact resources.keep (by decide) sel satisfied replay rfl rfl rfl
  · exact counts.keep (by decide) sel satisfied replay rfl rfl
  · exact stamps.keep (by decide) sel satisfied replay rfl rfl
  · exact tokens.keep (by decide) sel satisfied replay rfl rfl rfl
  · exact fun h => ((raised.entered len).2 h).elim

private theorem receiveAllowed {s : SpecState} (running : s.state.tx_phase = .Running)
    (nonempty : 0 < Quint.List.length s.state.call_stack) (turn : s.state.curr ≠ .Coord 0)
    (nonToken : ∀ i, s.state.curr ≠ .Token i)
    (phase : s.state.curr_cid_phase = .CallResultPending) : Allowed s .ReceiveCallResult := by
  cases hc : s.state.curr <;> simp_all [Allowed, action_allowed, FieldRepresentation.get, getFrom]

private theorem handleAllowed {s : SpecState} (running : s.state.tx_phase = .Running)
    (nonempty : 0 < Quint.List.length s.state.call_stack) (turn : s.state.curr ≠ .Coord 0)
    (nonToken : ∀ i, s.state.curr ≠ .Token i)
    (phase : s.state.curr_cid_phase = .NewResourceHandlePending) : Allowed s .ReceiveNewResourceHandle := by
  cases hc : s.state.curr <;> simp_all [Allowed, action_allowed, FieldRepresentation.get, getFrom]

/-- A result and a fresh handle take the same path back to the caller. Only the
handle binds the instance being popped in the caller's resolver. -/
theorem advanceReceive {events : EventSet} {op w m f s}
    (which : op = .receiveCallResult ∨ op = .receiveNewResourceHandle) (sel : ExecutionRows.Selected op w)
    (satisfied : circuit.Sat w) (replay : Replay m (circuit.events w) f)
    (rep : Represents (registers (circuit.stateIn w)) m s) (wf : WellFormed s) (available : RowAvailable events w) :
    ∃ t, MatchingStep events w s t ∧ Represents (registers (circuit.stateOut w)) f t ∧ t.state.tx_signers = s.state.tx_signers := by
  obtain ⟨tx, curr, phase, stack, head, depth, arenaLength, parentMap, ctx, frames, result, nextCoord, nextUtxo, _, resources, counts, stamps, tokens, _, _, scan, ordinals⟩ := rep
  have saved := wf.saved
  rw [registersIn] at tx curr phase stack head depth arenaLength ctx result nextCoord nextUtxo resources stamps tokens
  replace ctx : DispatchContext (EffectDictionary.length w) m s := ctx
  have methods := EffectDictionary.lengthPreserved satisfied
  have exec : op.isExecution = true := by rcases which with rfl | rfl <;> decide
  have running := ExecutionRows.rowRunning sel satisfied exec
  have ht := running.2.trans (running.1.symm.trans tx)
  have txPhase : s.state.tx_phase = .Running := by
    have eq := running.1.symm.trans tx
    revert eq; cases s.state.tx_phase <;> decide
  have receives : op.receives = true := by rcases which with rfl | rfl <;> rfl
  have facts := ExecutionRows.receiveFrame receives sel satisfied
  have target : word w FrameMemory.callTarget = word w (CircuitRow.column "COL_CURR_BEFORE") := by
    rcases which with rfl | rfl
    · exact (ExecutionRows.receivePhase sel satisfied).2
    · exact (ExecutionRows.handlePhase sel satisfied).2.1
  have nonToken (i : Int) (hc : s.state.curr = .Token i) : False := by
    rw [hc] at curr
    exact ExecutionRows.eventOwnerNotToken (Or.inr (Or.inr (Or.inr (which.imp_right Or.inl)))) sel satisfied i curr
  have nonempty : 0 < Quint.List.length s.state.call_stack := stack ▸ ExecutionRows.rowStackPositive sel satisfied exec
  have len : 0 < s.state.call_stack.length := by simpa [Quint.List.length] using nonempty
  have frameAddr := ExecutionRows.readFrameAddress (by rcases which with rfl | rfl <;> rfl) sel satisfied
  change word w FrameMemory.frame = word w (CircuitRow.column "COL_CALL_SP_BEFORE") - 1 at frameAddr
  change word w (CircuitRow.column "COL_CALL_SP_BEFORE") = (s.state.call_stack.length : Int) at stack
  rw [stack] at frameAddr
  obtain ⟨readCaller, readPhase⟩ := FrameMemory.receiveReads which sel satisfied replay
  rw [frameAddr] at readCaller readPhase
  have cells := frames.top len
  -- The frame was waiting for the coroutine that now has the turn.
  have caller : («utils::last» s.state.call_stack).caller = s.state.curr :=
    coroutineCode_injective ((cells.caller _ readCaller).symm.trans (target.trans curr))
  have resting := saved.resting len
  have turn := runningOfCode curr (ExecutionRows.rowCoroutinePositive sel satisfied exec)
  have notPush : op ≠ .pushEffectHandlerFrame := by rcases which with rfl | rfl <;> decide
  have notAdd : op ≠ .addEffectHandler := by rcases which with rfl | rfl <;> decide
  have parents := BoundaryReplay.parentUnwritten sel notPush replay
  have step : ∃ event owner resolver, owner = s.state.curr ∧
      MatchingStep events w s (afterReceiving s event owner resolver) ∧
      Resources (word w ResourceRows.instanceDepthAfter) f (afterReceiving s event owner resolver) := by
    rcases which with rfl | rfl
    · have pending : s.state.curr_cid_phase = .CallResultPending := by
        have eq := (congrArg (fun x : F => (x.val : Int)) (ExecutionRows.receivePhase sel satisfied).1).symm.trans phase
        revert eq; cases s.state.curr_cid_phase <;> decide
      have allowed := receiveAllowed txPhase nonempty turn nonToken pending
      exact ⟨.ReceiveCallResultEvent (Operands.result w), _, s.state.resource_resolver, caller,
        matchingStepOfBranch .receiveCallResult sel.active rfl
          (receiveStep s _ allowed (Operands.validResult w) caller
            ((result (Or.inr pending)).trans (resultTaken rfl sel satisfied)) (available _ sel.active)),
        resources.receive sel satisfied replay txPhase wf.invocations.unique _⟩
    · have pending : s.state.curr_cid_phase = .NewResourceHandlePending := by
        have eq := (congrArg (fun x : F => (x.val : Int)) (ExecutionRows.handlePhase sel satisfied).1).symm.trans phase
        revert eq; cases s.state.curr_cid_phase <;> decide
      have allowed := handleAllowed txPhase nonempty turn nonToken pending
      obtain ⟨fresh, out⟩ := resources.receiveHandle sel satisfied replay txPhase curr wf.context.instances wf.invocations.unique
      exact ⟨.ReceiveNewResourceHandleEvent (word w ResourceRows.handle), s.state.curr, _, rfl,
        matchingStepOfBranch .receiveNewResourceHandle sel.active rfl
          (receiveHandleStep s _ allowed caller fresh (available _ sel.active)), out⟩
  obtain ⟨event, owner, resolver, same, matched, out⟩ := step
  obtain ⟨name, dict, tables, _⟩ := ctx
  refine ⟨_, matched, ?_, rfl⟩
  constructor <;> try first | rw [registersOut] | rw [parents]
  case abiMethods => exact ordinals.keep (by rcases which with rfl | rfl <;> decide) sel satisfied replay rfl
  case output => exact outputStable (by rcases which with rfl | rfl <;> decide) sel satisfied scan rfl rfl rfl
  case lastInput => exact lastInputRunning running.2
  · exact ht
  · exact (ExecutionRows.rowCurrPreserved (by rcases which with rfl | rfl <;> decide) sel satisfied).trans
      (curr.trans (congrArg coroutineCode same.symm))
  · exact facts.1.trans (cells.savedPhase _ readPhase)
  · change word w (CircuitRow.column "COL_CALL_SP_AFTER") = Quint.List.length («utils::pop_last» s.state.call_stack)
    rw [popLast, ExecutionRows.receiveStack receives sel satisfied, stack]
    simp [Quint.List.length, List.length_take]
    omega
  · exact facts.2.1.trans head
  · exact facts.2.2.trans depth
  · exact (ExecutionRows.arenaStable notPush sel satisfied).trans arenaLength
  · exact parentMap
  · exact .cast methods ⟨name, EffectDictionary.keep replay dict, tablesKeep notPush notAdd sel replay tables,
      fun h => (resting.1 h).elim⟩
  · change CallFrames f («utils::pop_last» s.state.call_stack)
    rw [popLast]
    exact (frames.keep (FrameMemory.stable (by rcases which with rfl | rfl <;> decide) sel satisfied replay)).pop _
  · exact fun h => h.elim (fun h => (resting.2.1 h).elim) (fun h => (resting.2.2.1 h).elim)
  · exact (ExecutionRows.nextCoordStable (by rcases which with rfl | rfl <;> decide) sel satisfied).trans nextCoord
  · exact (ExecutionRows.nextUtxoStable (by rcases which with rfl | rfl <;> decide) sel satisfied).trans nextUtxo
  · exact fun h => ((saved.entered len).1 h).elim
  · exact out
  · exact counts.keep (by rcases which with rfl | rfl <;> decide) sel satisfied replay rfl rfl
  · exact stamps.keep (by rcases which with rfl | rfl <;> decide) sel satisfied replay rfl rfl
  · exact tokens.keep (by rcases which with rfl | rfl <;> decide) sel satisfied replay rfl rfl rfl
  · exact fun h => ((saved.entered len).2 h).elim

end TraceRefinement.Proof
