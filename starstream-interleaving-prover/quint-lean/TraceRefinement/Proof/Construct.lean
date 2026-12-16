import TraceRefinement.Proof.Basic
import TraceRefinement.Circuit.EffectMemory
import TraceRefinement.Circuit.FrameMemory

/-! A coordination script creates a UTXO and the UTXO enters its constructor. -/

open Veil StarstreamCircuit lean_bridge
open ProtogaLattice.Protocols.Memory.MemoryTrace (MemoryState Replay)
open CircuitRow (word)
open SignerROM (assertSignedBySelector requestedSigner)
open SignerBridge (Preloaded signerMember)
open PGLApplication (F)
open PopEffectHandlerFrame (popEffectHandlerFrameSelector effectDepthBefore effectDepthAfter)

namespace TraceRefinement.Proof

set_option maxRecDepth 8192

/-- Decode either side of the constructor handoff with the same operand functions. -/
private theorem pendingArguments {w} (side : String)
    (same : ∀ i : Fin 4, word w (CircuitRow.column ("COL_PENDING_VALUE" ++ side) i) =
      word w (CircuitRow.column "COL_ARGUMENT_ROOT" i)) :
    Operands.arguments w = (rowRegisters w side).pending.map Operands.centered := by
  change _ = ((List.range 4).map fun i => word w (CircuitRow.column ("COL_PENDING_VALUE" ++ side) i)).map Operands.centered
  rw [List.map_map]
  apply List.map_congr_left
  intro i hi
  exact congrArg Operands.centered (same ⟨i, List.mem_range.mp hi⟩).symm

private theorem pendingIdentity {w} (side : String)
    (same : ∀ i : Fin 8, word w (CircuitRow.column ("COL_PENDING_METHOD" ++ side) i) =
      word w (CircuitRow.column "COL_METHOD_HASH_VALUE" i)) :
    Operands.eventIdentity w =
      Operands.decodeIdentity fun i => ((rowRegisters w side).pendingIdentity[i]!).toNat := by
  apply Operands.decodeIdentity_congr
  intro i
  have limb := same i
  have cell : ((List.range 8).map fun j => word w (CircuitRow.column ("COL_PENDING_METHOD" ++ side) j))[i.val]! =
      word w (CircuitRow.column ("COL_PENDING_METHOD" ++ side) i) := by fin_cases i <;> rfl
  change _ = (((List.range 8).map fun j => word w (CircuitRow.column ("COL_PENDING_METHOD" ++ side) j))[i.val]!).toNat
  rw [cell, limb]
  rfl

/-- A constructor call allocates the next UTXO, pushes its constructor frame and gives it the turn. -/
theorem advanceNewUtxo {events : EventSet} {w m f s} (sel : ExecutionRows.Selected .newUtxo w)
    (satisfied : circuit.Sat w) (replay : Replay m (circuit.events w) f)
    (rep : Represents (registers (circuit.stateIn w)) m s) (available : RowAvailable events w) :
    ∃ t, MatchingStep events w s t ∧ Represents (registers (circuit.stateOut w)) f t ∧ t.state.tx_signers = s.state.tx_signers := by
  obtain ⟨tx, curr, phase, stack, head, depth, arenaLength, parentMap, ctx, frames, _, nextUtxo, _, resources⟩ := rep
  rw [registersIn] at tx curr phase stack head depth arenaLength ctx nextUtxo resources
  replace ctx : DispatchContext (EffectDictionary.length w) m s := ctx
  have methods := EffectDictionary.lengthPreserved satisfied
  have running := ExecutionRows.rowRunning sel satisfied
  have txPhase : s.state.tx_phase = .Running := by
    have eq := running.1.symm.trans tx
    revert eq
    cases s.state.tx_phase <;> decide
  have nonempty : 0 < Quint.List.length s.state.call_stack := stack ▸ ExecutionRows.rowStackPositive sel satisfied
  obtain ⟨phaseIn, phaseOut, depthOut, headOut⟩ := ExecutionRows.newUtxoPhase sel satisfied
  have live : s.state.curr_cid_phase = .Executing ∨ s.state.curr_cid_phase = .EffectHandlerExecuting := by
    change word w (CircuitRow.column "COL_CURR_PHASE_BEFORE") = _ at phase
    change word w (CircuitRow.column "COL_CURR_PHASE_BEFORE") = 0 ∨ word w (CircuitRow.column "COL_CURR_PHASE_BEFORE") = 4 at phaseIn
    simp only [phase] at phaseIn
    revert phaseIn
    cases s.state.curr_cid_phase <;> decide
  change word w (CircuitRow.column "COL_CURR_BEFORE") = _ at curr
  obtain ⟨c, isCoord⟩ : ∃ i, s.state.curr = .Coord i := by
    obtain ⟨index, code⟩ := ExecutionRows.newUtxoCaller sel satisfied
    rw [curr] at code
    cases hc : s.state.curr with
    | Coord i => exact ⟨i, rfl⟩
    | Utxo i =>
      rw [hc] at code
      simp only [coroutineCode, Encoding.packCoroutine, Encoding.CoroutineKind.Utxo] at code
      omega
    | Token i =>
      rw [hc] at code
      simp only [coroutineCode, Encoding.packCoroutine, Encoding.CoroutineKind.Token] at code
      omega
  have turn := runningOfCode curr (ExecutionRows.rowCoroutinePositive sel satisfied)
  have allowed : Allowed s .NewUtxo := by
    rcases live with h | h <;> simp_all [Allowed, action_allowed, FieldRepresentation.get, getFrom]
  let t := afterNewUtxo s (Operands.eventIdentity w) (Operands.arguments w)
  refine ⟨t, matchingStepOfBranch .newUtxo sel.active rfl
      (newUtxoStep _ _ _ allowed (Operands.validArguments w) (by rw [isCoord]; rfl) (available _ sel.active)), ?_, rfl⟩
  have parents := BoundaryReplay.parentUnwritten sel (by decide) replay
  have top : «utils::last» t.state.call_stack = {
      kind := .ConstructorCall, caller := s.state.curr,
      expected_arguments := Operands.arguments w, expected_result := «starstream::UNIT_VALUE»,
      expected_identity := some (Operands.eventIdentity w),
      saved_phase := s.state.curr_cid_phase, saved_effect_head := s.state.effect_head,
      saved_effect_depth := s.state.effect_local_depth } := by
    simp [t, afterNewUtxo, «utils::last», Quint.List.nth, Quint.List.length, List.getD_eq_getElem?_getD,
      show ¬(s.state.call_stack.length : Int) < 0 by omega]
  constructor <;> try first | rw [registersOut] | rw [parents]
  · exact running.2.trans (running.1.symm.trans tx)
  · change word w (CircuitRow.column "COL_CURR_AFTER") =
      Encoding.packCoroutine s.state.next_utxo_id Encoding.CoroutineKind.Utxo
    rw [ExecutionRows.transferTarget (Or.inr (Or.inr (Or.inr (Or.inr rfl)))) sel satisfied,
      ExecutionRows.newUtxoTarget sel satisfied,
      show word w (CircuitRow.column "COL_NEXT_UTXO_ID_BEFORE") = s.state.next_utxo_id from nextUtxo]
    rfl
  · exact congrArg (fun x : F => (x.val : Int)) phaseOut
  · change word w (CircuitRow.column "COL_CALL_SP_AFTER") = _
    simpa [t, afterNewUtxo, Quint.List.length] using (ExecutionRows.pushStack rfl sel satisfied).trans (congrArg (·+1) stack)
  · exact headOut.trans head
  · exact congrArg (fun x : F => (x.val : Int)) depthOut
  · exact (ExecutionRows.arenaStable (by decide) sel satisfied).trans arenaLength
  · exact parentMap
  · exact .cast methods (contextKeepGuest (by decide) (by decide) sel replay ctx rfl (fun h => by cases h))
  · have saves := ExecutionRows.pushSaves rfl sel satisfied
    have address : word w FrameMemory.frame = (s.state.call_stack.length : Int) :=
      (ExecutionRows.writeFrameAddress rfl sel satisfied).trans stack
    have writes := FrameMemory.pushWrites rfl sel satisfied replay
    rw [address] at writes
    obtain ⟨plain, flag⟩ := ExecutionRows.newUtxoFrame sel satisfied
    have effectCell : word w FrameMemory.isEffect = 0 := congrArg (fun x : F => (x.val : Int)) plain
    have ctorCell : word w FrameMemory.constructor = 1 := congrArg (fun x : F => (x.val : Int)) flag
    exact frames.push _ writes ⟨curr, ⟨fun on => (by rw [effectCell] at on; cases on), fun kind => (by cases kind)⟩,
      ⟨fun _ => rfl, fun _ => ctorCell⟩, saves.1.trans phase, saves.2.1.trans head, saves.2.2.trans depth⟩
  · exact fun h => by rcases h with h | h <;> cases h
  · exact (ExecutionRows.newUtxoAllocates sel satisfied).trans (congrArg (·+1) nextUtxo)
  · intro _
    rw [top]
    obtain ⟨args, identity⟩ := ExecutionRows.newUtxoHandoff sel satisfied
    exact ⟨pendingArguments "_AFTER" args, congrArg some (pendingIdentity "_AFTER" identity)⟩
  · exact resources.push sel satisfied replay txPhase nextUtxo _ _

/-- Entry checks the pending call against the top frame and starts the constructor body. -/
theorem advanceEnterConstructor {events : EventSet} {w m f s} (sel : ExecutionRows.Selected .enterConstructor w)
    (satisfied : circuit.Sat w) (replay : Replay m (circuit.events w) f)
    (rep : Represents (registers (circuit.stateIn w)) m s) (available : RowAvailable events w) :
    ∃ t, MatchingStep events w s t ∧ Represents (registers (circuit.stateOut w)) f t ∧ t.state.tx_signers = s.state.tx_signers := by
  obtain ⟨tx, curr, phase, stack, head, depth, arenaLength, parentMap, ctx, frames, _, nextUtxo, call, resources⟩ := rep
  rw [registersIn] at tx curr phase stack head depth arenaLength ctx nextUtxo call resources
  replace ctx : DispatchContext (EffectDictionary.length w) m s := ctx
  have running := ExecutionRows.rowRunning sel satisfied
  have txPhase : s.state.tx_phase = .Running := by
    have eq := running.1.symm.trans tx
    revert eq; cases s.state.tx_phase <;> decide
  obtain ⟨phaseIn, phaseOut, headOut, depthOut⟩ := ExecutionRows.enterConstructorPhase sel satisfied
  have entering : s.state.curr_cid_phase = .CtorEnterPending := by
    have eq : phaseCode s.state.curr_cid_phase = 6 :=
      phase.symm.trans (congrArg (fun x : F => (x.val : Int)) phaseIn)
    revert eq; cases s.state.curr_cid_phase <;> decide
  obtain ⟨i, code⟩ := ExecutionRows.enterConstructorUtxo sel satisfied
  have utxo : s.state.curr = .Utxo i := coroutineCode_injective (curr.symm.trans code)
  have nonempty : 0 < Quint.List.length s.state.call_stack := stack ▸ ExecutionRows.rowStackPositive sel satisfied
  have allowed : Allowed s .EnterConstructor := by
    simp [Allowed, action_allowed, FieldRepresentation.get, getFrom, txPhase, utxo, entering, nonempty]
  have kind : («utils::last» s.state.call_stack).kind = .ConstructorCall := by
    have len : 0 < s.state.call_stack.length := by simpa [Quint.List.length] using nonempty
    have addr : word w FrameMemory.frame = (s.state.call_stack.length : Int) - 1 :=
      (ExecutionRows.readFrameAddress rfl sel satisfied).trans (congrArg (· - 1) stack)
    have read := FrameMemory.enterConstructorRead sel satisfied replay
    rw [addr] at read
    exact ((frames.top len).constructor _ read).mp
      (congrArg (fun x : F => (x.val : Int)) (ExecutionRows.enterConstructorFrame sel satisfied))
  obtain ⟨args, identity⟩ := ExecutionRows.enterConstructorHandoff sel satisfied
  obtain ⟨expectedArgs, expectedIdentity⟩ := call entering
  have parents := BoundaryReplay.parentUnwritten sel (by decide) replay
  refine ⟨afterEnterConstructor s (Operands.eventIdentity w) (Operands.arguments w),
    matchingStepOfBranch .enterConstructor sel.active rfl
      (enterConstructorStep s _ _ allowed (by rw [utxo]; rfl) (Operands.validArguments w) kind
        (expectedArgs.trans (pendingArguments "_BEFORE" args).symm)
        (expectedIdentity.trans (congrArg some (pendingIdentity "_BEFORE" identity).symm))
        (available _ sel.active)), ?_, rfl⟩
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
  · exact (ExecutionRows.nextUtxoStable (by decide) sel satisfied).trans nextUtxo
  · exact fun h => by cases h
  · exact resources.keep (by decide) sel satisfied replay rfl rfl rfl

end TraceRefinement.Proof
