import TraceRefinement.Proof.Basic
import TraceRefinement.Circuit.EffectMemory

open StarstreamCircuit Starstream
open ProtogaLattice.Protocols.Memory.MemoryTrace (Replay)
open CircuitRow (word)

namespace TraceRefinement.Proof

set_option maxRecDepth 8192

private def afterSkipConsumed (s : SpecState) : SpecState :=
  { s with output_cursor := s.output_cursor + 1 }

private theorem skipConsumedStep (s : SpecState)
    (idle : s.abi_read_remaining = 0) (run : s.tx_phase = .Running)
    (root : s.curr = .Coord 0) (allocated : s.output_cursor < s.next_utxo_id)
    (dead : CoroutineId.Utxo s.output_cursor ∈ s.utxo_lifecycle ∧
      Table.get s.utxo_lifecycle (.Utxo s.output_cursor) = .Consumed) :
    Starstream.step s (.SkipConsumed) = some (afterSkipConsumed s) := by
  evalStep
  exact ⟨run, root, idle, allocated, dead.1, dead.2, rfl⟩

private def afterGetStorage (s : SpecState) (storage : List Int) : SpecState :=
  { s with
      tx_outputs := s.tx_outputs ++ [{ utxo := s.output_cursor, storage, methods := [] }]
      output_cursor := s.output_cursor + 1
      abi_read_remaining := Table.get s.abi_method_count (.Utxo s.output_cursor)
      abi_read_ordinal := 0 }

private theorem getStorageStep (s : SpecState) (storage : List Int)
    (idle : s.abi_read_remaining = 0) (run : s.tx_phase = .Running)
    (root : s.curr = .Coord 0) (allocated : s.output_cursor < s.next_utxo_id)
    (count : CoroutineId.Utxo s.output_cursor ∈ s.abi_method_count)
    (live : CoroutineId.Utxo s.output_cursor ∈ s.utxo_lifecycle ∧
      Table.get s.utxo_lifecycle (.Utxo s.output_cursor) = .Live)
    (valid : valid_value storage = true) :
    Starstream.step s (.GetStorage storage) = some (afterGetStorage s storage) := by
  evalStep
  exact ⟨run, root, idle, allocated, live.1, live.2, valid, count, rfl⟩

private def outputTokenIndex (s : SpecState) := s.output_cursor - s.next_utxo_id

private def afterGetTokenStorage (s : SpecState) (_typeId : Int) (storage : List Int) : SpecState :=
  let i := outputTokenIndex s
  let owner := Table.get s.token_owners (.Token i)
  { s with
      output_tokens := s.output_tokens ++ [
        { token := i, owner := coroutine_local_id owner, storage }]
      output_cursor := s.output_cursor + 1 }

private theorem getTokenStorageStep (s : SpecState) (typeId : Int) (storage : List Int)
    (idle : s.abi_read_remaining = 0) (run : s.tx_phase = .Running)
    (root : s.curr = .Coord 0)
    (lo : 0 ≤ outputTokenIndex s) (hi : outputTokenIndex s < s.next_token_id)
    (mem : CoroutineId.Token (outputTokenIndex s) ∈ s.token_type_ids)
    (typed : Table.get s.token_type_ids (.Token (outputTokenIndex s)) = typeId)
    (owned : CoroutineId.Token (outputTokenIndex s) ∈ s.token_owners)
    (utxo : is_utxo (Table.get s.token_owners (.Token (outputTokenIndex s))) = true)
    (valid : valid_value storage = true) :
    Starstream.step s (.GetTokenStorage typeId storage) = some (afterGetTokenStorage s typeId storage) := by
  evalStep
  refine ⟨run, root, idle, lo, hi, mem, typed, owned, ?_⟩
  unfold outputTokenIndex at *
  dsimp only [afterGetTokenStorage, outputTokenIndex]
  cases h : Table.get s.token_owners (.Token (s.output_cursor - s.next_utxo_id)) <;>
    rw [h] at utxo <;> try contradiction
  exact (guard_bind ..).mpr ⟨valid, rfl⟩

private def afterReadAbi (s : SpecState) (method : String) : SpecState :=
  { s with
      tx_outputs := s.tx_outputs.dropLast ++ [{ Slots.last s.tx_outputs with
        methods := (Slots.last s.tx_outputs).methods ++ [method] }]
      abi_read_remaining := s.abi_read_remaining - 1
      abi_read_ordinal := s.abi_read_ordinal + 1 }

private theorem readAbiStep (s : SpecState) (method : String)
    (run : s.tx_phase = .Running) (remaining : 0 < s.abi_read_remaining)
    (output : 0 < s.tx_outputs.length)
    (present : CoroutineId.Utxo (s.output_cursor - 1) ∈ s.abi_registrations)
    (lo : 0 ≤ s.abi_read_ordinal)
    (hi : s.abi_read_ordinal < Slots.length (Table.get s.abi_registrations (.Utxo (s.output_cursor - 1))))
    (registered : Slots.nth (Table.get s.abi_registrations (.Utxo (s.output_cursor - 1)))
      s.abi_read_ordinal = method) :
    Starstream.step s (.ReadAbi method) = some (afterReadAbi s method) := by
  evalStep
  exact ⟨run, remaining, present, lo, hi, registered, output, rfl⟩

private def afterFinalizeCoordinator (s : SpecState) : SpecState :=
  { s with
      next_coordinator_to_finalize := s.next_coordinator_to_finalize + 1 }

private theorem finalizeCoordinatorStep (s : SpecState)
    (idle : s.abi_read_remaining = 0) (run : s.tx_phase = .Running)
    (root : s.curr = .Coord 0)
    (complete : s.output_cursor = s.next_utxo_id + s.next_token_id)
    (allocated : s.next_coordinator_to_finalize < s.next_coordinator_id) :
    Starstream.step s (.FinalizeCoordinator) = some (afterFinalizeCoordinator s) := by
  evalStep
  exact ⟨run, root, idle, complete, allocated, rfl⟩

private def afterFinishTransaction (s : SpecState) : SpecState :=
  { s with tx_phase := .Finished }

private theorem finishTransactionStep (s : SpecState)
    (idle : s.abi_read_remaining = 0) (run : s.tx_phase = .Running)
    (root : s.curr = .Coord 0)
    (outputs : s.output_cursor = s.next_utxo_id + s.next_token_id)
    (coordinators : s.next_coordinator_to_finalize = s.next_coordinator_id) :
    Starstream.step s (.FinishTransaction) = some (afterFinishTransaction s) := by
  evalStep
  exact ⟨run, root, coordinators, idle, outputs, rfl⟩

/-- Scan the outputs and coordinators, then finish the transaction. -/
theorem advanceOutput {op w m f s}
    (which : OutputRows.outputOpcode op) (sel : ExecutionRows.Selected op w)
    (satisfied : circuit.Sat w) (replay : Replay m (circuit.events w) f)
    (rep : Represents (registers (circuit.stateIn w)) m s) (wf : WellFormed s)
    (owner : circuit.env w ExecutionRows.Opcode.getTokenStorage.selector = 1 →
      ∃ i, word w ResourceRows.outputTokenOwner = coroutineCode (.Utxo i)) :
    ∃ t, MatchingStep w s t ∧ Represents (registers (circuit.stateOut w)) f t ∧
      t.tx_signers = s.tx_signers := by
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
  change word w OutputRows.cursor = s.output_cursor at cursor
  change word w OutputRows.coordCursor = s.next_coordinator_to_finalize at coord
  have step : s.curr = .Coord 0 ∧ txPhaseCode t.tx_phase ≠ txPhaseCode .Loading ∧
      word w (CircuitRow.column "COL_TX_PHASE_AFTER") = txPhaseCode t.tx_phase ∧
      word w (CircuitRow.column "COL_CURR_PHASE_AFTER") = word w (CircuitRow.column "COL_CURR_PHASE_BEFORE") ∧
      word w (CircuitRow.column "COL_EFFECT_HEAD_AFTER") = word w (CircuitRow.column "COL_EFFECT_HEAD_BEFORE") ∧
      word w (CircuitRow.column "COL_EFFECT_DEPTH_AFTER") = word w (CircuitRow.column "COL_EFFECT_DEPTH_BEFORE") ∧
      MatchingStep w s t ∧ OutputScan (rowRegisters w "_AFTER") t := by
    rcases which with scans | rfl
    · obtain ⟨before, txOut, current, idle, phaseOut, headOut, depthOut⟩ := OutputRows.state sel satisfied scans
      have running : s.tx_phase = .Running := by
        have eq := before.symm.trans tx
        revert eq; cases s.tx_phase <;> decide
      have root : s.curr = .Coord 0 := coroutineCode_injective (curr.symm.trans current)
      have ready := remaining.symm.trans idle
      have phaseEq : txPhaseCode t.tx_phase =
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
          have step := finishTransactionStep s ready running root complete done
          exact ⟨matchingStep .finishTransaction sel.active rfl step, same.trans cursor,
            kept.trans remaining, ordinal.trans indexBefore, (OutputRows.coordStable (by decide) sel satisfied).trans coord⟩
        obtain ⟨bound, inc⟩ := OutputRows.finalizeCoordinator sel satisfied
        have allocated : s.next_coordinator_to_finalize < s.next_coordinator_id :=
          coord ▸ nextCoord ▸ bound
        have step := finalizeCoordinatorStep s ready running root complete allocated
        exact ⟨matchingStep .finalizeCoordinator sel.active rfl step,
          same.trans cursor, kept.trans remaining, ordinal.trans indexBefore, inc.trans (congrArg (· + 1) coord)⟩
      have advanced := (OutputRows.advance sel satisfied scans).trans (congrArg (· + 1) cursor)
      have sameCoord := (OutputRows.coordStable
        (by rcases scans with (rfl | rfl) | rfl <;> decide) sel satisfied).trans coord
      rcases scans with scans | rfl
      · have lo : 0 ≤ s.output_cursor := cursor ▸ Int.natCast_nonneg _
        have hi : s.output_cursor < s.next_utxo_id :=
          cursor ▸ nextUtxo ▸ OutputRows.allocated scans sel satisfied
        have mem := wf.allocatedUtxo _ lo hi
        have read := OutputRows.readCount scans sel satisfied replay
        rw [cursor] at read
        have count := (counts _ _ read).1 (wf.targets _ mem).2.1
        rcases scans with rfl | rfl
        · obtain ⟨zero, kept, ordinal⟩ := OutputRows.skip sel satisfied
          have dead := wf.output.consumed wf.lifecycle running root lo hi (count.symm.trans zero)
          have step := skipConsumedStep s ready running root hi dead
          exact ⟨matchingStep .skipConsumed sel.active rfl step,
            advanced, kept.trans remaining, ordinal.trans indexBefore, sameCoord⟩
        · obtain ⟨positive, loaded, reset⟩ := OutputRows.getStorage sel satisfied
          have live := wf.output.live wf.lifecycle lo hi (count ▸ positive)
          have step := getStorageStep s _ ready running root hi (wf.targets _ mem).2.1 live (Operands.validResult w)
          exact ⟨matchingStep .getStorage sel.active rfl step, advanced, loaded.trans count, reset, sameCoord⟩
      · have bounds := OutputRows.getTokenStorage sel satisfied
        dsimp only at bounds
        change word w (CircuitRow.column "COL_NEXT_UTXO_ID_BEFORE") = s.next_utxo_id at nextUtxo
        have allocator : word w (CircuitRow.column "COL_NEXT_TOKEN_ID_BEFORE") = s.next_token_id := tokens.allocator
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
        have step := getTokenStorageStep s _ _ ready running root lo hi mem typed.symm owned
          (by rw [utxo]; rfl) (Operands.validResult w)
        exact ⟨matchingStep .getTokenStorage sel.active rfl step,
          advanced, kept.trans remaining, ordinal.trans indexBefore, sameCoord⟩
    · obtain ⟨positive, dec, inc⟩ := OutputRows.readCounters sel satisfied
      obtain ⟨txOut, phaseOut, headOut, depthOut, kept⟩ := OutputRows.readState sel satisfied
      have pos : 0 < s.abi_read_remaining := remaining ▸ positive
      obtain ⟨run, root, output, lo, hi, index, size⟩ := wf.abi.pending pos
      obtain ⟨count, present⟩ := (wf.targets _ (wf.allocatedUtxo _ lo hi)).2
      rw [wf.abi.lengths _ count] at size
      have method := ordinals.read sel satisfied replay cursor indexBefore present index (by omega)
      have read := readAbiStep s _ run pos output present index (by omega) method
      have notLoading : txPhaseCode s.tx_phase ≠ txPhaseCode .Loading := by rw [run]; decide
      exact ⟨root, notLoading, txOut.trans tx, phaseOut, headOut, depthOut,
        matchingStep .readAbi sel.active rfl read, kept.trans cursor,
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
