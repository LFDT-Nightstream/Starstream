import TraceRefinement.Proof.Basic
import TraceRefinement.Circuit.EffectMemory

open Veil StarstreamCircuit lean_bridge
open ProtogaLattice.Protocols.Memory.MemoryTrace (Replay)
open CircuitRow (word)

namespace TraceRefinement.Proof

set_option maxRecDepth 8192

private def afterSkipConsumed (s : SpecState) : SpecState :=
  { last_event := .SkipConsumedEvent, state := { s.state with output_cursor := s.state.output_cursor + 1 } }

private theorem skipConsumedStep {events : EventSet} (s : SpecState)
    (idle : s.state.abi_read_remaining = 0) (run : s.state.tx_phase = .Running)
    (root : s.state.curr = .Coord 0) (allocated : s.state.output_cursor < s.state.next_utxo_id)
    (dead : CoroutineId.Utxo s.state.output_cursor ∈ s.state.utxo_lifecycle ∧
      Quint.Map.get s.state.utxo_lifecycle (.Utxo s.state.output_cursor) = .Consumed)
    (available : lean_bridge.Event.SkipConsumedEvent ∈ events) :
    BridgeStep events s .take_skip_consumed (afterSkipConsumed s) := by
  simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_skip_consumed.ext.derived_eq,
    take_skip_consumed.ext.tr, finalization_allowed, execution_finished]
  refine ⟨.SkipConsumedEvent, available, rfl, idle, ?_, allocated, dead.2, rfl⟩
  simp [FieldRepresentation.get, getFrom, run, root]

private def afterGetStorage (s : SpecState) (storage : List Int) : SpecState :=
  { last_event := .GetStorageEvent storage, state := { s.state with
      tx_outputs := s.state.tx_outputs ++ [{ utxo := s.state.output_cursor, storage, methods := [] }]
      output_cursor := s.state.output_cursor + 1
      abi_read_remaining := Quint.Map.get s.state.abi_method_count (.Utxo s.state.output_cursor)
      abi_read_ordinal := 0 } }

private theorem getStorageStep {events : EventSet} (s : SpecState) (storage : List Int)
    (idle : s.state.abi_read_remaining = 0) (run : s.state.tx_phase = .Running)
    (root : s.state.curr = .Coord 0) (allocated : s.state.output_cursor < s.state.next_utxo_id)
    (live : CoroutineId.Utxo s.state.output_cursor ∈ s.state.utxo_lifecycle ∧
      Quint.Map.get s.state.utxo_lifecycle (.Utxo s.state.output_cursor) = .Live)
    (valid : «starstream::valid_value» storage = true)
    (available : lean_bridge.Event.GetStorageEvent storage ∈ events) :
    BridgeStep events s .take_get_storage (afterGetStorage s storage) := by
  simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_get_storage.ext.derived_eq,
    take_get_storage.ext.tr, finalization_allowed, execution_finished]
  refine ⟨.GetStorageEvent storage, available, rfl, idle, ?_, allocated, live.2, valid, rfl⟩
  simp [FieldRepresentation.get, getFrom, run, root]

private def outputTokenIndex (s : SpecState) := s.state.output_cursor - s.state.next_utxo_id

private def afterGetTokenStorage (s : SpecState) (typeId : Int) (storage : List Int) : SpecState :=
  let i := outputTokenIndex s
  let owner := Quint.Map.get s.state.token_owners (.Token i)
  { last_event := .GetTokenStorageEvent { token_type_id := typeId, storage }, state := { s.state with
      output_tokens := s.state.output_tokens ++ [
        { token := i, owner := «starstream::coroutine_local_id» owner, storage }]
      output_cursor := s.state.output_cursor + 1 } }

private theorem getTokenStorageStep {events : EventSet} (s : SpecState) (typeId : Int) (storage : List Int)
    (idle : s.state.abi_read_remaining = 0) (run : s.state.tx_phase = .Running)
    (root : s.state.curr = .Coord 0)
    (lo : 0 ≤ outputTokenIndex s) (hi : outputTokenIndex s < s.state.next_token_id)
    (typed : Quint.Map.get s.state.token_type_ids (.Token (outputTokenIndex s)) = typeId)
    (owned : CoroutineId.Token (outputTokenIndex s) ∈ s.state.token_owners)
    (utxo : «starstream::is_utxo» (Quint.Map.get s.state.token_owners (.Token (outputTokenIndex s))) = true)
    (valid : «starstream::valid_value» storage = true)
    (available : lean_bridge.Event.GetTokenStorageEvent { token_type_id := typeId, storage } ∈ events) :
    BridgeStep events s .take_get_token_storage (afterGetTokenStorage s typeId storage) := by
  simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_get_token_storage.ext.derived_eq,
    take_get_token_storage.ext.tr, finalization_allowed, execution_finished]
  refine ⟨.GetTokenStorageEvent { token_type_id := typeId, storage }, available, rfl, ?_, idle,
    lo, hi, typed, (Quint.Map.mem_keys _ _).mpr owned, utxo, valid, rfl⟩
  simp [FieldRepresentation.get, getFrom, run, root]

private def afterReadAbi (s : SpecState) (method : String) : SpecState :=
  { last_event := .ReadAbiEvent method, state := { s.state with
      tx_outputs := s.state.tx_outputs.modify (s.state.tx_outputs.length - 1)
        (fun last => { last with methods := last.methods ++ [method] })
      abi_read_remaining := s.state.abi_read_remaining - 1
      abi_read_ordinal := s.state.abi_read_ordinal + 1 } }

private theorem readAbiStep {events : EventSet} (s : SpecState) (method : String)
    (run : s.state.tx_phase = .Running) (remaining : 0 < s.state.abi_read_remaining)
    (output : 0 < s.state.tx_outputs.length)
    (registered : Quint.List.nth (Quint.Map.get s.state.abi_registrations (.Utxo (s.state.output_cursor - 1)))
      s.state.abi_read_ordinal = method)
    (available : lean_bridge.Event.ReadAbiEvent method ∈ events) :
    BridgeStep events s .take_read_abi (afterReadAbi s method) := by
  simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_read_abi.ext.derived_eq,
    take_read_abi.ext.tr]
  refine ⟨.ReadAbiEvent method, available, rfl, run, remaining, registered, ?_⟩
  have index : ((s.state.tx_outputs.length : Int) - 1).toNat = s.state.tx_outputs.length - 1 := by omega
  simp only [afterReadAbi, List.modify_eq_set, «utils::last», Quint.List.nth_eq,
    Quint.List.replaceAt, Quint.List.length, FieldRepresentation.get, getFrom, id,
    ite_eq_right (by omega : ¬ (s.state.tx_outputs.length : Int) - 1 < 0), index]
  rfl

private def afterFinalizeCoordinator (s : SpecState) : SpecState :=
  { last_event := .FinalizeCoordinatorEvent, state := { s.state with
      next_coordinator_to_finalize := s.state.next_coordinator_to_finalize + 1 } }

private theorem finalizeCoordinatorStep {events : EventSet} (s : SpecState)
    (idle : s.state.abi_read_remaining = 0) (run : s.state.tx_phase = .Running)
    (root : s.state.curr = .Coord 0)
    (complete : s.state.output_cursor = s.state.next_utxo_id + s.state.next_token_id)
    (allocated : s.state.next_coordinator_to_finalize < s.state.next_coordinator_id)
    (available : lean_bridge.Event.FinalizeCoordinatorEvent ∈ events) :
    BridgeStep events s .take_finalize_coordinator (afterFinalizeCoordinator s) := by
  simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_finalize_coordinator.ext.derived_eq,
    take_finalize_coordinator.ext.tr, finalization_allowed, execution_finished]
  refine ⟨.FinalizeCoordinatorEvent, available, rfl, ?_, idle, complete, allocated, rfl⟩
  simp [FieldRepresentation.get, getFrom, run, root]

private def afterFinishTransaction (s : SpecState) : SpecState :=
  { last_event := .FinishTransactionEvent, state := { s.state with tx_phase := .Finished } }

private theorem finishTransactionStep {events : EventSet} (s : SpecState)
    (idle : s.state.abi_read_remaining = 0) (run : s.state.tx_phase = .Running)
    (root : s.state.curr = .Coord 0)
    (outputs : s.state.output_cursor = s.state.next_utxo_id + s.state.next_token_id)
    (coordinators : s.state.next_coordinator_to_finalize = s.state.next_coordinator_id)
    (available : lean_bridge.Event.FinishTransactionEvent ∈ events) :
    BridgeStep events s .take_finish_transaction (afterFinishTransaction s) := by
  simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_finish_transaction.ext.derived_eq,
    take_finish_transaction.ext.tr, finalization_allowed, execution_finished]
  refine ⟨.FinishTransactionEvent, available, rfl, coordinators, idle, ?_, outputs, rfl⟩
  simp [FieldRepresentation.get, getFrom, run, root]

/-- Scan the outputs and coordinators, then finish the transaction. -/
theorem advanceOutput {events : EventSet} {op w m f s}
    (which : OutputRows.outputOpcode op) (sel : ExecutionRows.Selected op w)
    (satisfied : circuit.Sat w) (replay : Replay m (circuit.events w) f)
    (rep : Represents (registers (circuit.stateIn w)) m s) (wf : WellFormed s) (available : RowAvailable events w)
    (owner : circuit.env w ExecutionRows.Opcode.getTokenStorage.selector = 1 →
      ∃ i, word w ResourceRows.outputTokenOwner = coroutineCode (.Utxo i)) :
    ∃ t, MatchingStep events w s t ∧ Represents (registers (circuit.stateOut w)) f t ∧
      t.state.tx_signers = s.state.tx_signers := by
  obtain ⟨tx, curr, phase, stack, head, depth, arenaLength, parentMap, ctx, frames, result, nextCoord, nextUtxo, _,
    resources, counts, stamps, tokens, _, _, scan, ordinals⟩ := rep
  rw [registersIn] at tx curr phase stack head depth arenaLength ctx nextCoord nextUtxo resources stamps tokens result
  replace ctx : DispatchContext (EffectDictionary.length w) m s := ctx
  let t := if op = .readAbi then afterReadAbi s (Operands.eventIdentity w)
    else if op = .finishTransaction then afterFinishTransaction s
    else if op = .finalizeCoordinator then afterFinalizeCoordinator s
    else if op = .getTokenStorage then afterGetTokenStorage s (word w ResourceRows.tokenTypeId) (Operands.result w)
    else if op = .skipConsumed then afterSkipConsumed s else afterGetStorage s (Operands.result w)
  obtain ⟨cursor, remaining, indexBefore, coord⟩ := scan
  change word w OutputRows.cursor = s.state.output_cursor at cursor
  change word w OutputRows.coordCursor = s.state.next_coordinator_to_finalize at coord
  have step : s.state.curr = .Coord 0 ∧ txPhaseCode t.state.tx_phase ≠ txPhaseCode .Loading ∧
      word w (CircuitRow.column "COL_TX_PHASE_AFTER") = txPhaseCode t.state.tx_phase ∧
      word w (CircuitRow.column "COL_CURR_PHASE_AFTER") = word w (CircuitRow.column "COL_CURR_PHASE_BEFORE") ∧
      word w (CircuitRow.column "COL_EFFECT_HEAD_AFTER") = word w (CircuitRow.column "COL_EFFECT_HEAD_BEFORE") ∧
      word w (CircuitRow.column "COL_EFFECT_DEPTH_AFTER") = word w (CircuitRow.column "COL_EFFECT_DEPTH_BEFORE") ∧
      MatchingStep events w s t ∧ OutputScan (rowRegisters w "_AFTER") t := by
    rcases which with scans | rfl
    · obtain ⟨before, txOut, current, idle, phaseOut, headOut, depthOut⟩ := OutputRows.state sel satisfied scans
      have running : s.state.tx_phase = .Running := by
        have eq := before.symm.trans tx
        revert eq; cases s.state.tx_phase <;> decide
      have root : s.state.curr = .Coord 0 := coroutineCode_injective (curr.symm.trans current)
      have ready := remaining.symm.trans idle
      have phaseEq : txPhaseCode t.state.tx_phase =
          (if op = .finishTransaction then Encoding.TxPhase.Finished else Encoding.TxPhase.Running) := by
        rcases scans with ((rfl | rfl) | rfl) | (rfl | rfl) <;> first | rfl | exact congrArg txPhaseCode running
      refine ⟨root, by rw [phaseEq]; split <;> decide, txOut.trans phaseEq.symm, phaseOut, headOut, depthOut, ?_⟩
      rcases scans with scans | last
      case inr =>
        have full := OutputRows.outputsComplete sel satisfied last
        have complete := cursor.symm.trans (full.trans (congrArg₂ (· + ·) nextUtxo tokens.allocator))
        obtain ⟨same, kept, ordinal⟩ := OutputRows.stable (by rcases last with rfl | rfl <;> decide) sel satisfied
        rcases last with rfl | rfl
        case inr =>
          have done := coord.symm.trans ((OutputRows.coordinatorsComplete sel satisfied).trans nextCoord)
          have step := finishTransactionStep s ready running root complete done (available _ sel.active)
          exact ⟨matchingStepOfBranch .finishTransaction sel.active rfl step, same.trans cursor,
            kept.trans remaining, ordinal.trans indexBefore, (OutputRows.coordStable (by decide) sel satisfied).trans coord⟩
        obtain ⟨bound, inc⟩ := OutputRows.finalizeCoordinator sel satisfied
        have allocated : s.state.next_coordinator_to_finalize < s.state.next_coordinator_id :=
          coord ▸ nextCoord ▸ bound
        have step := finalizeCoordinatorStep s ready running root complete allocated (available _ sel.active)
        exact ⟨matchingStepOfBranch .finalizeCoordinator sel.active rfl step,
          same.trans cursor, kept.trans remaining, ordinal.trans indexBefore, inc.trans (congrArg (· + 1) coord)⟩
      have advanced := (OutputRows.advance sel satisfied scans).trans (congrArg (· + 1) cursor)
      have sameCoord := (OutputRows.coordStable
        (by rcases scans with (rfl | rfl) | rfl <;> decide) sel satisfied).trans coord
      rcases scans with scans | rfl
      · have lo : 0 ≤ s.state.output_cursor := cursor ▸ Int.natCast_nonneg _
        have hi : s.state.output_cursor < s.state.next_utxo_id :=
          cursor ▸ nextUtxo ▸ OutputRows.allocated scans sel satisfied
        have mem := wf.allocatedUtxo _ lo hi
        have read := OutputRows.readCount scans sel satisfied replay
        rw [cursor] at read
        have count := (counts _ _ read).1 (wf.targets _ mem).2.1
        rcases scans with rfl | rfl
        · obtain ⟨zero, kept, ordinal⟩ := OutputRows.skip sel satisfied
          have dead := wf.output.consumed wf.lifecycle running root lo hi (count.symm.trans zero)
          have step := skipConsumedStep s ready running root hi dead (available _ sel.active)
          exact ⟨matchingStepOfBranch .skipConsumed sel.active rfl step,
            advanced, kept.trans remaining, ordinal.trans indexBefore, sameCoord⟩
        · obtain ⟨positive, loaded, reset⟩ := OutputRows.getStorage sel satisfied
          have live := wf.output.live wf.lifecycle lo hi (count ▸ positive)
          have step := getStorageStep s _ ready running root hi live (Operands.validResult w) (available _ sel.active)
          exact ⟨matchingStepOfBranch .getStorage sel.active rfl step, advanced, loaded.trans count, reset, sameCoord⟩
      · have bounds := OutputRows.getTokenStorage sel satisfied
        dsimp only at bounds
        change word w (CircuitRow.column "COL_NEXT_UTXO_ID_BEFORE") = s.state.next_utxo_id at nextUtxo
        have allocator : word w (CircuitRow.column "COL_NEXT_TOKEN_ID_BEFORE") = s.state.next_token_id := tokens.allocator
        rw [cursor, nextUtxo, allocator] at bounds
        obtain ⟨lo, hi, address, kept, ordinal⟩ := bounds
        obtain ⟨typeRead, ownerRead⟩ := ResourceMemory.outputToken sel satisfied replay
        change word w (CircuitRow.column "COL_EVENT_OWNER") = coroutineCode (.Token (outputTokenIndex s)) at address
        rw [address] at typeRead ownerRead
        have mem := wf.types.typed (wf.context.root root).2.1 _ lo hi
        have typed := tokens.tokenTypes _ mem _ typeRead
        obtain ⟨j, packed⟩ := owner sel.active
        obtain ⟨bound, code⟩ := tokens.owners _ _ ownerRead
        have owned := bound.mpr fun zero => by
          have eq : CoroutineId.Utxo j = .Coord 0 := coroutineCode_injective (packed.symm.trans zero)
          contradiction
        have utxo := coroutineCode_injective ((code owned).symm.trans packed)
        have step := getTokenStorageStep s _ _ ready running root lo hi typed.symm owned
          (by rw [utxo]; rfl) (Operands.validResult w) (available _ sel.active)
        exact ⟨matchingStepOfBranch .getTokenStorage sel.active rfl step,
          advanced, kept.trans remaining, ordinal.trans indexBefore, sameCoord⟩
    · obtain ⟨positive, dec, inc⟩ := OutputRows.readCounters sel satisfied
      obtain ⟨txOut, phaseOut, headOut, depthOut, kept⟩ := OutputRows.readState sel satisfied
      have pos : 0 < s.state.abi_read_remaining := remaining ▸ positive
      obtain ⟨run, root, output, lo, hi, index, size⟩ := wf.abi.pending pos
      obtain ⟨count, present⟩ := (wf.targets _ (wf.allocatedUtxo _ lo hi)).2
      rw [wf.abi.lengths _ count] at size
      have method := ordinals.read sel satisfied replay cursor indexBefore present index (by omega)
      have read := readAbiStep s _ run pos output method (available _ sel.active)
      have notLoading : txPhaseCode s.state.tx_phase ≠ txPhaseCode .Loading := by rw [run]; decide
      exact ⟨root, notLoading, txOut.trans tx, phaseOut, headOut, depthOut,
        matchingStepOfBranch .readAbi sel.active rfl read, kept.trans cursor,
        dec.trans (congrArg (· - 1) remaining), inc.trans (congrArg (· + 1) indexBefore),
        (OutputRows.coordStable (by decide) sel satisfied).trans coord⟩
  obtain ⟨root, notLoading, txOut, phaseOut, headOut, depthOut, matched, scanOut⟩ := step
  refine ⟨t, matched, ?_, by rcases which with (((rfl | rfl) | rfl) | (rfl | rfl)) | rfl <;> rfl⟩
  have pendingKept := OutputRows.pending sel satisfied which
  obtain ⟨noSearch, noCtor, noCall⟩ := wf.context.root root
  rcases which with (((rfl | rfl) | rfl) | (rfl | rfl)) | rfl <;> (
    have parents := BoundaryReplay.parentUnwritten sel (by decide) replay
    constructor <;> try first | rw [registersOut] | rw [parents]
    case abiMethods => exact ordinals.keep (by decide) sel satisfied replay rfl
    case output => exact scanOut
    case lastInput => exact fun loading => (notLoading (txOut.symm.trans loading)).elim
    case resources =>
      have kept := resources.keep (t := s) (by decide) sel satisfied replay rfl rfl rfl
      refine ⟨?_, kept.cells, kept.resolver, kept.active, ?_⟩
      · first | exact kept.count | exact fun h => nomatch h
      · first | exact kept.loading | exact fun h => nomatch h
    case result =>
      intro pending
      refine (result pending).trans (congrArg (List.map Operands.centered) ?_)
      change ((List.range 4).map fun i => word w (CircuitRow.column "COL_PENDING_VALUE_BEFORE" i)) =
        ((List.range 4).map fun i => word w (CircuitRow.column "COL_PENDING_VALUE_AFTER" i))
      apply List.map_congr_left
      intro i hi
      exact (pendingKept ⟨i, List.mem_range.mp hi⟩).symm
    exacts [
      txOut, (ExecutionRows.rowCurrPreserved (by decide) sel satisfied).trans curr,
      phaseOut.trans phase, (ExecutionRows.stackStable (by decide) sel satisfied).trans stack,
      headOut.trans head, depthOut.trans depth, (ExecutionRows.arenaStable (by decide) sel satisfied).trans arenaLength,
      parentMap, .cast (EffectDictionary.lengthPreserved satisfied)
        (contextKeepGuest (by decide) (by decide) sel replay ctx rfl noSearch),
      frames.keep (FrameMemory.stable (by decide) sel satisfied replay),
      (ExecutionRows.nextCoordStable (by decide) sel satisfied).trans nextCoord,
      (ExecutionRows.nextUtxoStable (by decide) sel satisfied).trans nextUtxo,
      fun h => (noCtor h).elim,
      counts.keep (by decide) sel satisfied replay rfl rfl,
      stamps.keep (by decide) sel satisfied replay rfl rfl,
      tokens.keep (by decide) sel satisfied replay rfl rfl rfl,
      fun h => (noCall h).elim])

end TraceRefinement.Proof
