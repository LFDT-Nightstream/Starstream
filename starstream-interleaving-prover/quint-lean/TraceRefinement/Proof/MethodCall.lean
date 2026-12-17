import TraceRefinement.Proof.Basic
import TraceRefinement.Spec.MethodCall

open Veil StarstreamCircuit lean_bridge
open ProtogaLattice.Protocols.Memory.MemoryTrace (Replay)
open CircuitRow (word)
open PGLApplication (F)

namespace TraceRefinement.Proof

set_option maxRecDepth 8192

/-- An enabled selector identifies a live target at a method call boundary. -/
theorem advanceCallMethod {events : EventSet} {w m f s} (sel : ExecutionRows.Selected .callMethod w)
    (satisfied : circuit.Sat w) (replay : Replay m (circuit.events w) f)
    (rep : Represents (registers (circuit.stateIn w)) m s) (wf : WellFormed s) (available : RowAvailable events w) :
    ∃ t, MatchingStep events w s t ∧ Represents (registers (circuit.stateOut w)) f t ∧
      t.state.tx_signers = s.state.tx_signers := by
  obtain ⟨running, coord, _, allowed, _⟩ := scriptCallGuard (by decide) sel satisfied rep
  let resource := word w ResourceRows.handle
  let method := Operands.eventIdentity w
  let arguments := Operands.arguments w
  have saved := programFrames (by decide) sel satisfied replay rep arguments (some method)
  obtain ⟨tx, curr, phase, stack, head, depth, arenaLength, parentMap, ctx, frames, _, nextCoord, nextUtxo, _, resources, counts, stamps, tokens, _⟩ := rep
  rw [registersIn] at tx curr phase stack head depth arenaLength ctx nextCoord nextUtxo resources stamps tokens
  replace ctx : DispatchContext (EffectDictionary.length w) m s := ctx
  obtain ⟨bound, utxo, answer⟩ := stamps.query (by decide) resources.resolver wf sel satisfied replay curr
  have enabled := answer.mpr (Or.inl rfl)
  obtain ⟨_present, live⟩ := wf.lifecycle.callable enabled
  have target : word w ResourceRows.callTarget = coroutineCode (resolved s resource) := by
    rw [← MethodMemory.callTarget sel satisfied, (MethodMemory.resolved (by decide) sel satisfied).2]
    exact congrArg coroutineCode utxo.symm
  have idle := resources.idle sel satisfied replay target utxo
  let t := afterCallMethod s resource method arguments
  refine ⟨t, matchingStepOfBranch .callMethod sel.active rfl
    (callMethodStep s resource method arguments allowed (Operands.validArguments w) coord bound enabled idle live
      (available _ sel.active)), ?_, rfl⟩
  obtain ⟨_, phaseOut, depthOut, headOut⟩ := ExecutionRows.scriptCallPhase (by decide) sel satisfied
  have parents := BoundaryReplay.parentUnwritten sel (by decide) replay
  have pushing : ExecutionRows.Opcode.callMethod.pushes = true := rfl
  constructor <;> try first | rw [registersOut] | rw [parents]
  · have run := ExecutionRows.rowRunning sel satisfied
    exact run.2.trans (run.1.symm.trans tx)
  · exact (ExecutionRows.transferTarget (by decide) sel satisfied).trans target
  · exact congrArg (fun x : F => (x.val : Int)) phaseOut
  · change word w (CircuitRow.column "COL_CALL_SP_AFTER") = _
    simpa [t, afterCallMethod, Quint.List.length] using
      (ExecutionRows.pushStack pushing sel satisfied).trans (congrArg (·+1) stack)
  · exact headOut.trans head
  · exact congrArg (fun x : F => (x.val : Int)) depthOut
  · exact (ExecutionRows.arenaStable (by decide) sel satisfied).trans arenaLength
  · exact parentMap
  · exact .cast (EffectDictionary.lengthPreserved satisfied)
      (contextKeepGuest (by decide) (by decide) sel replay ctx rfl (fun h => by cases h))
  · exact saved
  · exact fun h => by rcases h with h | h <;> cases h
  · exact (ExecutionRows.nextCoordStable (by decide) sel satisfied).trans nextCoord
  · exact (ExecutionRows.nextUtxoStable (by decide) sel satisfied).trans nextUtxo
  · exact fun h => by cases h
  · exact resources.push (by decide) sel satisfied replay running target rfl rfl
  · exact counts.keep (by decide) sel satisfied replay rfl rfl
  · exact stamps.keep (by decide) sel satisfied replay rfl rfl
  · exact tokens.keep (by decide) sel satisfied replay rfl rfl rfl
  · intro _
    have turn : t.state.curr = .Utxo (word w MethodMemory.index) := utxo
    rw [turn]
    have top : «utils::last» t.state.call_stack = {
        kind := .ProgramCall, caller := s.state.curr, expected_arguments := arguments,
        expected_result := «starstream::UNIT_VALUE», expected_identity := some method,
        saved_phase := s.state.curr_cid_phase, saved_effect_head := s.state.effect_head,
        saved_effect_depth := s.state.effect_local_depth } := by
      simp [t, afterCallMethod, «utils::last», Quint.List.nth, Quint.List.length, List.getD_eq_getElem?_getD,
        show ¬(s.state.call_stack.length : Int) < 0 by omega]
    refine And.intro ?_ ?clearedSlots
    case clearedSlots =>
      have empty : t.state.pending_resources = «starstream::empty_pending_resources» :=
        wf.pending.clear allowed (by decide)
      rw [empty]
      have cleared := ResourceRows.methodResources sel satisfied
      exact congrArg₂ List.cons (cleared 0) (congrArg₂ List.cons (cleared 1)
        (congrArg₂ List.cons (cleared 2) (congrArg₂ List.cons (cleared 3) rfl)))
    unfold PendingCall
    rw [top]
    obtain ⟨args, identity⟩ := ExecutionRows.callHandoff (by decide) sel satisfied
    exact ⟨pendingArguments "_AFTER" args, congrArg some (pendingIdentity "_AFTER" identity)⟩

/-- Enter a UTXO method on the program frame supplied by CallMethod. -/
theorem advanceEnterMethod {events : EventSet} {w m f s} (scope : MethodEntry w)
    (sel : ExecutionRows.Selected .enterCall w)
    (satisfied : circuit.Sat w) (replay : Replay m (circuit.events w) f)
    (rep : Represents (registers (circuit.stateIn w)) m s) (wf : WellFormed s) (available : RowAvailable events w) :
    ∃ t, MatchingStep events w s t ∧ Represents (registers (circuit.stateOut w)) f t ∧
      t.state.tx_signers = s.state.tx_signers := by
  obtain ⟨tx, curr, phase, stack, head, depth, arenaLength, parentMap, ctx, frames, _, nextCoord, nextUtxo, _, resources, counts, stamps,
    tokens, call⟩ := rep
  rw [registersIn] at tx curr phase stack head depth arenaLength ctx nextCoord nextUtxo resources stamps tokens call
  replace ctx : DispatchContext (EffectDictionary.length w) m s := ctx
  have running := ExecutionRows.rowRunning sel satisfied
  have txPhase : s.state.tx_phase = .Running := by
    have eq := running.1.symm.trans tx
    revert eq; cases s.state.tx_phase <;> decide
  obtain ⟨phaseIn, phaseOut, headOut, depthOut⟩ := ExecutionRows.programEntryPhase (by decide) sel satisfied
  have entering : s.state.curr_cid_phase = .CallEnterPending := by
    have eq : phaseCode s.state.curr_cid_phase = 7 :=
      phase.symm.trans (congrArg (fun x : F => (x.val : Int)) phaseIn)
    revert eq; cases s.state.curr_cid_phase <;> decide
  obtain ⟨i, code⟩ := scope
  have utxo : s.state.curr = .Utxo i := coroutineCode_injective (curr.symm.trans code)
  have nonempty : 0 < Quint.List.length s.state.call_stack := stack ▸ ExecutionRows.rowStackPositive sel satisfied
  have allowed : Allowed s .EnterCall := by
    simp [Allowed, action_allowed, FieldRepresentation.get, getFrom, utxo, entering, txPhase, nonempty]
  have kind : («utils::last» s.state.call_stack).kind = .ProgramCall := by
    have len : 0 < s.state.call_stack.length := by simpa [Quint.List.length] using nonempty
    have addr : word w FrameMemory.frame = (s.state.call_stack.length : Int) - 1 :=
      (ExecutionRows.readFrameAddress rfl sel satisfied).trans (congrArg (· - 1) stack)
    obtain ⟨effect, ctor⟩ := FrameMemory.enterCallReads sel satisfied replay
    rw [addr] at effect ctor
    obtain ⟨noEffect, noCtor⟩ := ExecutionRows.enterCallFrame sel satisfied
    have plain := (frames.top len).isEffect _ effect
    have regular := (frames.top len).constructor _ ctor
    have e : word w FrameMemory.isEffect = 0 := congrArg (fun x : F => (x.val : Int)) noEffect
    have c : word w FrameMemory.constructor = 0 := congrArg (fun x : F => (x.val : Int)) noCtor
    rw [e] at plain
    rw [c] at regular
    cases h : («utils::last» s.state.call_stack).kind <;>
      first | rfl | exact absurd (plain.mpr h) (by decide) | exact absurd (regular.mpr h) (by decide)
  have pending := call entering
  rw [utxo] at pending
  obtain ⟨⟨expectedArgs, expectedIdentity⟩, slots⟩ := pending
  obtain ⟨args, identity⟩ := ExecutionRows.entryHandoff (by decide) sel satisfied
  have arguments := expectedArgs.trans (pendingArguments "_BEFORE" args).symm
  have method := expectedIdentity.trans (congrArg some (pendingIdentity "_BEFORE" identity).symm)
  have empty := Or.resolve_right wf.pending (by
    rintro ⟨_, _, coord⟩
    cases utxo.symm.trans coord)
  have noArgs : ResourceRows.NoArguments .enterCall w := by
    intro _ j
    rw [empty] at slots
    have zero := congrArg (fun xs : List Int => xs[j.val]!) slots
    fin_cases j <;> exact zero
  have observed : rowEvent w .enterCall = enterMethodEvent (Operands.eventIdentity w) (Operands.arguments w) := by
    obtain ⟨kinds, handles⟩ := ResourceRows.methodOperands sel satisfied noArgs
    have handle (n : Nat) (h : n < 4) : word w (CircuitRow.column "COL_CALL_HANDLE" n) = 0 :=
      handles ⟨n, h⟩
    simp only [rowEvent, resourceArguments, kinds, show List.range 4 = [0, 1, 2, 3] by rfl, List.map_cons, List.map_nil,
      handle 0 (by decide), handle 1 (by decide), handle 2 (by decide), handle 3 (by decide)]
    rfl
  refine ⟨afterEnterMethod s (Operands.eventIdentity w) (Operands.arguments w),
    matchingStepOfBranch .enterCall sel.active observed
      (enterMethodStep s _ _ allowed (Operands.validArguments w) kind arguments method empty
        (observed ▸ available .enterCall sel.active)),
    ?_, rfl⟩
  have parents := BoundaryReplay.parentUnwritten sel (by decide) replay
  constructor <;> try first | rw [registersOut] | rw [parents]
  · exact running.2.trans (running.1.symm.trans tx)
  · exact (ExecutionRows.rowCurrPreserved (by decide) sel satisfied).trans curr
  · exact congrArg (fun x : F => (x.val : Int)) phaseOut
  · exact (ExecutionRows.stackStable (by decide) sel satisfied).trans stack
  · exact headOut.trans head
  · exact depthOut.trans depth
  · exact (ExecutionRows.arenaStable (by decide) sel satisfied).trans arenaLength
  · exact parentMap
  · exact .cast (EffectDictionary.lengthPreserved satisfied)
      (contextKeepGuest (by decide) (by decide) sel replay ctx rfl (fun h => by cases h))
  · exact frames.keep (FrameMemory.stable (by decide) sel satisfied replay)
  · exact fun h => by rcases h with h | h <;> cases h
  · exact (ExecutionRows.nextCoordStable (by decide) sel satisfied).trans nextCoord
  · exact (ExecutionRows.nextUtxoStable (by decide) sel satisfied).trans nextUtxo
  · exact fun h => by cases h
  · exact resources.keep (by decide) sel satisfied replay rfl rfl rfl noArgs
  · exact counts.keep (by decide) sel satisfied replay rfl rfl
  · exact stamps.keep (by decide) sel satisfied replay rfl rfl
  · exact tokens.keep (by decide) sel satisfied replay rfl rfl rfl
  · exact fun h => by cases h

end TraceRefinement.Proof
