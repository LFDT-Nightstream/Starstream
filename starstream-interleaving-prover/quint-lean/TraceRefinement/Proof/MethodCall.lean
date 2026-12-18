import TraceRefinement.Proof.Basic
import TraceRefinement.Spec.MethodCall

open Veil StarstreamCircuit lean_bridge
open ProtogaLattice.Protocols.Memory.MemoryTrace (Replay)
open CircuitRow (word)
open ResourceRows (resourceSlots)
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
  obtain ⟨tx, curr, phase, stack, head, depth, arenaLength, parentMap, ctx, frames, _, nextCoord, nextUtxo, _, resources, counts, stamps, tokens, _, _, scan, ordinals⟩ := rep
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
  case abiMethods => exact ordinals.keep (by decide) sel satisfied replay rfl
  case output => exact outputStable (by decide) sel satisfied scan rfl rfl rfl
  case lastInput => exact lastInputRunning (ExecutionRows.rowRunning sel satisfied (by decide)).2
  · have run := ExecutionRows.rowRunning sel satisfied (by decide)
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
  · exact resources.push (by decide) sel satisfied replay running target rfl rfl rfl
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
      change (List.range resourceSlots).map (fun i => word w (CircuitRow.column "COL_PENDING_RESOURCES_AFTER" i)) =
        (List.range resourceSlots).map (fun _ => (0 : Int))
      exact List.map_congr_left fun i hi => ResourceRows.methodResources sel satisfied ⟨i, List.mem_range.mp hi⟩
    unfold PendingCall
    rw [top]
    obtain ⟨args, identity⟩ := ExecutionRows.callHandoff (by decide) sel satisfied
    exact ⟨pendingArguments "_AFTER" args, congrArg some (pendingIdentity "_AFTER" identity)⟩

end TraceRefinement.Proof
