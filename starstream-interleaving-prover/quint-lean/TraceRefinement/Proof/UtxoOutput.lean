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

/-- Both output rows advance past one UTXO. Its ABI count determines
whether to skip it or emit storage and start reading its methods. -/
theorem advanceUtxoOutput {events : EventSet} {op w m f s}
    (which : OutputRows.scansUtxo op) (sel : ExecutionRows.Selected op w)
    (satisfied : circuit.Sat w) (replay : Replay m (circuit.events w) f)
    (rep : Represents (registers (circuit.stateIn w)) m s) (wf : WellFormed s) (available : RowAvailable events w) :
    ∃ t, MatchingStep events w s t ∧ Represents (registers (circuit.stateOut w)) f t ∧
      t.state.tx_signers = s.state.tx_signers := by
  obtain ⟨tx, curr, phase, stack, head, depth, arenaLength, parentMap, ctx, frames, result, nextCoord, nextUtxo, _,
    resources, counts, stamps, tokens, _, _, scan⟩ := rep
  rw [registersIn] at tx curr phase stack head depth arenaLength ctx nextCoord nextUtxo resources stamps tokens result
  replace ctx : DispatchContext (EffectDictionary.length w) m s := ctx
  obtain ⟨before, txOut, current, idle, phaseOut, headOut, depthOut⟩ := OutputRows.state which sel satisfied
  have running : s.state.tx_phase = .Running := by
    have eq := before.symm.trans tx
    revert eq; cases s.state.tx_phase <;> decide
  have root : s.state.curr = .Coord 0 := coroutineCode_injective (curr.symm.trans current)
  have cursor : word w OutputRows.cursor = s.state.output_cursor := scan.1
  have lo : 0 ≤ s.state.output_cursor := cursor ▸ Int.natCast_nonneg _
  have hi : s.state.output_cursor < s.state.next_utxo_id :=
    cursor ▸ nextUtxo ▸ OutputRows.allocated which sel satisfied
  have mem := wf.allocatedUtxo _ lo hi
  have read := OutputRows.readCount which sel satisfied replay
  rw [cursor] at read
  have count := (counts _ _ read).1 (wf.targets _ mem).2.1
  have ready := scan.2.1.symm.trans idle
  have advanced := (OutputRows.advance which sel satisfied).trans (congrArg (· + 1) cursor)
  let t := if op = .skipConsumed then afterSkipConsumed s else afterGetStorage s (Operands.result w)
  have step : MatchingStep events w s t ∧ OutputScan (rowRegisters w "_AFTER") t := by
    rcases which with rfl | rfl
    · obtain ⟨zero, kept, ordinal⟩ := OutputRows.skip sel satisfied
      have dead := wf.output.consumed wf.lifecycle running root lo hi (count.symm.trans zero)
      have step := skipConsumedStep s ready running root hi dead (available _ sel.active)
      exact ⟨matchingStepOfBranch .skipConsumed sel.active rfl step,
        advanced, kept.trans scan.2.1, ordinal.trans scan.2.2⟩
    · obtain ⟨positive, loaded, reset⟩ := OutputRows.getStorage sel satisfied
      have live := wf.output.live wf.lifecycle lo hi (count ▸ positive)
      have step := getStorageStep s _ ready running root hi live (Operands.validResult w) (available _ sel.active)
      exact ⟨matchingStepOfBranch .getStorage sel.active rfl step, advanced, loaded.trans count, reset⟩
  refine ⟨t, step.1, ?_, by rcases which with rfl | rfl <;> rfl⟩
  have pendingKept := OutputRows.pending which sel satisfied
  obtain ⟨noSearch, noCtor, noCall⟩ := wf.context.root root
  rcases which with rfl | rfl <;> (
    have parents := BoundaryReplay.parentUnwritten sel (by decide) replay
    constructor <;> try first | rw [registersOut] | rw [parents]
    case output => exact step.2
    case lastInput => exact lastInputRunning txOut
    case result =>
      intro pending
      refine (result pending).trans (congrArg (List.map Operands.centered) ?_)
      change ((List.range 4).map fun i => word w (CircuitRow.column "COL_PENDING_VALUE_BEFORE" i)) =
        ((List.range 4).map fun i => word w (CircuitRow.column "COL_PENDING_VALUE_AFTER" i))
      apply List.map_congr_left
      intro i hi
      exact (pendingKept ⟨i, List.mem_range.mp hi⟩).symm
    exacts [
      txOut.trans (before.symm.trans tx), (ExecutionRows.rowCurrPreserved (by decide) sel satisfied).trans curr,
      phaseOut.trans phase, (ExecutionRows.stackStable (by decide) sel satisfied).trans stack,
      headOut.trans head, depthOut.trans depth, (ExecutionRows.arenaStable (by decide) sel satisfied).trans arenaLength,
      parentMap, .cast (EffectDictionary.lengthPreserved satisfied)
        (contextKeepGuest (by decide) (by decide) sel replay ctx rfl noSearch),
      frames.keep (FrameMemory.stable (by decide) sel satisfied replay),
      (ExecutionRows.nextCoordStable (by decide) sel satisfied).trans nextCoord,
      (ExecutionRows.nextUtxoStable (by decide) sel satisfied).trans nextUtxo,
      fun h => (noCtor h).elim,
      resources.keep (by decide) sel satisfied replay rfl rfl rfl,
      counts.keep (by decide) sel satisfied replay rfl rfl,
      stamps.keep (by decide) sel satisfied replay rfl rfl,
      tokens.keep (by decide) sel satisfied replay rfl rfl rfl,
      fun h => (noCall h).elim])

end TraceRefinement.Proof
