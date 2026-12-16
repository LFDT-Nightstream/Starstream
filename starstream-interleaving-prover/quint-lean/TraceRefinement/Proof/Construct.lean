import TraceRefinement.Proof.Basic
import TraceRefinement.Circuit.EffectMemory
import TraceRefinement.Circuit.FrameMemory

/-! Constructor calls and entries for UTXOs and tokens. -/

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

/-- A constructor call allocates the next UTXO or token, pushes its constructor frame and gives it the turn. -/
theorem advanceConstructor {events : EventSet} (minting : Bool) {w m f s}
    (sel : ExecutionRows.Selected (ExecutionRows.constructorCall minting) w)
    (satisfied : circuit.Sat w) (replay : Replay m (circuit.events w) f)
    (rep : Represents (registers (circuit.stateIn w)) m s) (available : RowAvailable events w) :
    ∃ t, MatchingStep events w s t ∧ Represents (registers (circuit.stateOut w)) f t ∧ t.state.tx_signers = s.state.tx_signers := by
  obtain ⟨tx, curr, phase, stack, head, depth, arenaLength, parentMap, ctx, frames, _, nextUtxo, _, resources, tokens⟩ := rep
  rw [registersIn] at tx curr phase stack head depth arenaLength ctx nextUtxo resources tokens
  replace ctx : DispatchContext (EffectDictionary.length w) m s := ctx
  have methods := EffectDictionary.lengthPreserved satisfied
  have running := ExecutionRows.rowRunning sel satisfied
  have txPhase : s.state.tx_phase = .Running := by
    have eq := running.1.symm.trans tx
    revert eq
    cases s.state.tx_phase <;> decide
  have nonempty : 0 < Quint.List.length s.state.call_stack := stack ▸ ExecutionRows.rowStackPositive sel satisfied
  obtain ⟨phaseIn, phaseOut, depthOut, headOut⟩ := ExecutionRows.constructorPhase sel satisfied
  have live : s.state.curr_cid_phase = .Executing ∨ s.state.curr_cid_phase = .EffectHandlerExecuting := by
    change word w (CircuitRow.column "COL_CURR_PHASE_BEFORE") = _ at phase
    change word w (CircuitRow.column "COL_CURR_PHASE_BEFORE") = 0 ∨ word w (CircuitRow.column "COL_CURR_PHASE_BEFORE") = 4 at phaseIn
    simp only [phase] at phaseIn
    revert phaseIn
    cases s.state.curr_cid_phase <;> decide
  change word w (CircuitRow.column "COL_CURR_BEFORE") = _ at curr
  obtain ⟨index, code⟩ := ExecutionRows.constructorCaller sel satisfied
  have isCoord : s.state.curr = .Coord index := by
    apply coroutineCode_injective
    rw [← curr, code]
    change 4 * index = 4 * index + 0
    omega
  have turn := runningOfCode curr (ExecutionRows.rowCoroutinePositive sel satisfied)
  have allowed : Allowed s .NewUtxo := by
    rcases live with h | h <;> simp_all [Allowed, action_allowed, FieldRepresentation.get, getFrom]
  have target : word w (CircuitRow.column "COL_CALL_TARGET") = coroutineCode (constructorTarget s minting) := by
    cases minting
    · exact (ExecutionRows.newUtxoTarget sel satisfied).trans
        (congrArg (fun i => 4 * i + 1) nextUtxo)
    · exact (ExecutionRows.mintTarget sel satisfied).trans
        (congrArg (fun i => 4 * i + 2) tokens.allocator)
  have pushing : (ExecutionRows.constructorCall minting).pushes = true := by cases minting <;> rfl
  let t := afterConstructor s minting (Operands.eventIdentity w) (Operands.arguments w)
  have matched : MatchingStep events w s t := by
    refine matchingStepOfBranch (branch := .take_call_constructor) (ExecutionRows.constructorCall minting)
      sel.active (by cases minting <;> rfl) ?_
    refine constructorStep s minting (Operands.eventIdentity w) (Operands.arguments w) allowed (Operands.validArguments w) (by rw [isCoord]; rfl) ?_
    cases minting <;> exact available _ sel.active
  refine ⟨t, matched, ?_, rfl⟩
  have parents := BoundaryReplay.parentUnwritten sel (by cases minting <;> decide) replay
  have top : «utils::last» t.state.call_stack = {
      kind := .ConstructorCall, caller := s.state.curr,
      expected_arguments := Operands.arguments w, expected_result := «starstream::UNIT_VALUE»,
      expected_identity := some (Operands.eventIdentity w),
      saved_phase := s.state.curr_cid_phase, saved_effect_head := s.state.effect_head,
      saved_effect_depth := s.state.effect_local_depth } := by
    simp [t, afterConstructor, «utils::last», Quint.List.nth, Quint.List.length, List.getD_eq_getElem?_getD,
      show ¬(s.state.call_stack.length : Int) < 0 by omega]
  constructor <;> try first | rw [registersOut] | rw [parents]
  · exact running.2.trans (running.1.symm.trans tx)
  · exact (ExecutionRows.transferTarget
      (Or.inr (Or.inr (Or.inr (Or.inr (by cases minting <;> decide))))) sel satisfied).trans target
  · exact congrArg (fun x : F => (x.val : Int)) phaseOut
  · change word w (CircuitRow.column "COL_CALL_SP_AFTER") = _
    simpa [t, afterConstructor, Quint.List.length] using (ExecutionRows.pushStack pushing sel satisfied).trans (congrArg (·+1) stack)
  · exact headOut.trans head
  · exact congrArg (fun x : F => (x.val : Int)) depthOut
  · exact (ExecutionRows.arenaStable (by cases minting <;> decide) sel satisfied).trans arenaLength
  · exact parentMap
  · exact .cast methods (contextKeepGuest (by cases minting <;> decide) (by cases minting <;> decide) sel replay ctx rfl (fun h => by cases h))
  · have saves := ExecutionRows.pushSaves pushing sel satisfied
    have address : word w FrameMemory.frame = (s.state.call_stack.length : Int) :=
      (ExecutionRows.writeFrameAddress pushing sel satisfied).trans stack
    have writes := FrameMemory.pushWrites pushing sel satisfied replay
    rw [address] at writes
    obtain ⟨plain, flag⟩ := ExecutionRows.constructorFrame sel satisfied
    have effectCell : word w FrameMemory.isEffect = 0 := congrArg (fun x : F => (x.val : Int)) plain
    have ctorCell : word w FrameMemory.constructor = 1 := congrArg (fun x : F => (x.val : Int)) flag
    exact frames.push _ writes ⟨curr, ⟨fun on => (by rw [effectCell] at on; cases on), fun kind => (by cases kind)⟩,
      ⟨fun _ => rfl, fun _ => ctorCell⟩, saves.1.trans phase, saves.2.1.trans head, saves.2.2.trans depth⟩
  · exact fun h => by rcases h with h | h <;> cases h
  · cases minting
    · exact (ExecutionRows.newUtxoAllocates sel satisfied).trans (congrArg (·+1) nextUtxo)
    · exact (ExecutionRows.nextUtxoStable (by decide) sel satisfied).trans nextUtxo
  · intro _
    rw [top]
    obtain ⟨args, identity⟩ := ExecutionRows.constructorHandoff sel satisfied
    exact ⟨pendingArguments "_AFTER" args, congrArg some (pendingIdentity "_AFTER" identity)⟩
  · exact resources.push sel satisfied replay txPhase target _ _
  · exact tokens.allocate sel satisfied replay _ _

/-- Entry checks the pending call against the top frame and starts the constructor body. -/
theorem advanceEnterConstructor {events : EventSet} (minting : Bool) {w m f s}
    (sel : ExecutionRows.Selected (ExecutionRows.constructorEntry minting) w)
    (satisfied : circuit.Sat w) (replay : Replay m (circuit.events w) f)
    (rep : Represents (registers (circuit.stateIn w)) m s) (available : RowAvailable events w) :
    ∃ t, MatchingStep events w s t ∧ Represents (registers (circuit.stateOut w)) f t ∧ t.state.tx_signers = s.state.tx_signers := by
  obtain ⟨tx, curr, phase, stack, head, depth, arenaLength, parentMap, ctx, frames, _, nextUtxo, call, resources, tokens⟩ := rep
  rw [registersIn] at tx curr phase stack head depth arenaLength ctx nextUtxo call resources tokens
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
  have turn := runningOfCode curr (ExecutionRows.rowCoroutinePositive sel satisfied)
  have nonempty : 0 < Quint.List.length s.state.call_stack := stack ▸ ExecutionRows.rowStackPositive sel satisfied
  have allowed : Allowed s .EnterConstructor := by
    cases hc : s.state.curr <;> simp_all [Allowed, action_allowed, FieldRepresentation.get, getFrom]
  have kind : («utils::last» s.state.call_stack).kind = .ConstructorCall := by
    have len : 0 < s.state.call_stack.length := by simpa [Quint.List.length] using nonempty
    have addr : word w FrameMemory.frame = (s.state.call_stack.length : Int) - 1 :=
      (ExecutionRows.readFrameAddress (by cases minting <;> rfl) sel satisfied).trans (congrArg (· - 1) stack)
    have read := FrameMemory.enterConstructorRead sel satisfied replay
    rw [addr] at read
    exact ((frames.top len).constructor _ read).mp
      (congrArg (fun x : F => (x.val : Int)) (ExecutionRows.enterConstructorFrame sel satisfied))
  obtain ⟨args, identity⟩ := ExecutionRows.enterConstructorHandoff sel satisfied
  obtain ⟨expectedArgs, expectedIdentity⟩ := call entering
  have parents := BoundaryReplay.parentUnwritten sel (by cases minting <;> decide) replay
  have arguments := expectedArgs.trans (pendingArguments "_BEFORE" args).symm
  have ctor := expectedIdentity.trans (congrArg some (pendingIdentity "_BEFORE" identity).symm)
  let entered (event : lean_bridge.Event) (interfaces : Quint.Map CoroutineId Int) : SpecState :=
    { last_event := event, state := { s.state with
        curr_cid_phase := .ConstructorExecuting, token_interfaces := interfaces } }
  have step : ∃ event interfaces, MatchingStep events w s (entered event interfaces) ∧
      Tokens (word w (CircuitRow.column "COL_NEXT_TOKEN_ID_AFTER")) f (entered event interfaces) := by
    cases minting
    · obtain ⟨i, code⟩ := ExecutionRows.enterConstructorUtxo sel satisfied
      have utxo : s.state.curr = .Utxo i := coroutineCode_injective (curr.symm.trans code)
      refine ⟨rowEvent w .enterConstructor, s.state.token_interfaces, ?_, ?_⟩
      · exact matchingStepOfBranch .enterConstructor sel.active rfl
          (enterConstructorStep s _ _ allowed (by rw [utxo]; rfl) (Operands.validArguments w) kind
            arguments ctor (available _ sel.active))
      · exact tokens.keep (by decide) sel satisfied replay rfl rfl
    · obtain ⟨i, code⟩ := ExecutionRows.enterMintToken sel satisfied
      have token : s.state.curr = .Token i := coroutineCode_injective (curr.symm.trans code)
      let id := word w ResourceRows.interfaceId
      exact ⟨rowEvent w .enterMint, Quint.Map.put s.state.token_interfaces s.state.curr id,
        matchingStepOfBranch .enterMint sel.active rfl
          (enterMintStep s _ _ id allowed token (Operands.validArguments w) kind arguments ctor
            (available _ sel.active)),
        tokens.enterMint sel satisfied replay curr (Operands.eventIdentity w) (Operands.arguments w)⟩
  obtain ⟨event, interfaces, matched, out⟩ := step
  refine ⟨_, matched, ?_, rfl⟩
  constructor <;> try first | rw [registersOut] | rw [parents]
  · exact running.2.trans (running.1.symm.trans tx)
  · exact (ExecutionRows.rowCurrPreserved (by cases minting <;> decide) sel satisfied).trans curr
  · exact congrArg (fun x : F => (x.val : Int)) phaseOut
  · exact (ExecutionRows.stackStable (by cases minting <;> decide) sel satisfied).trans stack
  · exact headOut.trans head
  · exact depthOut.trans depth
  · exact (ExecutionRows.arenaStable (by cases minting <;> decide) sel satisfied).trans arenaLength
  · exact parentMap
  · exact .cast (EffectDictionary.lengthPreserved satisfied)
      (contextKeepGuest (by cases minting <;> decide) (by cases minting <;> decide) sel replay ctx rfl (fun h => by cases h))
  · exact frames.keep (FrameMemory.stable (by cases minting <;> decide) sel satisfied replay)
  · exact fun h => by rcases h with h | h <;> cases h
  · exact (ExecutionRows.nextUtxoStable (by cases minting <;> decide) sel satisfied).trans nextUtxo
  · exact fun h => by cases h
  · exact resources.keep (by cases minting <;> decide) sel satisfied replay rfl rfl rfl
  · exact out

end TraceRefinement.Proof
