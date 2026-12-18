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

/-- Once the entry script has returned, a zero ABI count at the cursor
identifies a consumed UTXO. Skipping it preserves the entry script's result. -/
theorem advanceSkipConsumed {events : EventSet} {w m f s} (sel : ExecutionRows.Selected .skipConsumed w)
    (satisfied : circuit.Sat w) (replay : Replay m (circuit.events w) f)
    (rep : Represents (registers (circuit.stateIn w)) m s) (wf : WellFormed s) (available : RowAvailable events w) :
    ∃ t, MatchingStep events w s t ∧ Represents (registers (circuit.stateOut w)) f t ∧
      t.state.tx_signers = s.state.tx_signers := by
  obtain ⟨tx, curr, phase, stack, head, depth, arenaLength, parentMap, ctx, frames, result, nextCoord, nextUtxo, _,
    resources, counts, stamps, tokens, _, _, scan⟩ := rep
  rw [registersIn] at tx curr phase stack head depth arenaLength ctx nextCoord nextUtxo resources stamps tokens result
  replace ctx : DispatchContext (EffectDictionary.length w) m s := ctx
  obtain ⟨before, txOut, current, idle, remaining, phaseOut, headOut, depthOut⟩ := OutputRows.state sel satisfied
  have running : s.state.tx_phase = .Running := by
    have eq := before.symm.trans tx
    revert eq; cases s.state.tx_phase <;> decide
  have root : s.state.curr = .Coord 0 := coroutineCode_injective (curr.symm.trans current)
  have cursor : word w OutputRows.cursor = s.state.output_cursor := scan.1
  have lo : 0 ≤ s.state.output_cursor := cursor ▸ Int.natCast_nonneg _
  have hi : s.state.output_cursor < s.state.next_utxo_id :=
    cursor ▸ nextUtxo ▸ OutputRows.allocated sel satisfied
  have mem := wf.allocatedUtxo _ lo hi
  have read := OutputRows.readZero sel satisfied replay
  rw [cursor] at read
  have zero := ((counts _ _ read).1 (wf.targets _ mem).2.1).symm
  have dead := wf.output.consumed wf.lifecycle running root lo hi zero
  have step := skipConsumedStep s (scan.2.symm.trans idle) running root hi dead (available _ sel.active)
  refine ⟨afterSkipConsumed s, matchingStepOfBranch .skipConsumed sel.active rfl step, ?_, rfl⟩
  have parents := BoundaryReplay.parentUnwritten sel (by decide) replay
  obtain ⟨noSearch, noCtor, noCall⟩ := wf.context.root root
  constructor <;> try first | rw [registersOut] | rw [parents]
  case output => exact ⟨(OutputRows.advance sel satisfied).trans (congrArg (· + 1) cursor), remaining.trans scan.2⟩
  case lastInput => exact lastInputRunning txOut
  case result =>
    intro pending
    refine (result pending).trans (congrArg (List.map Operands.centered) ?_)
    change ((List.range 4).map fun i => word w (CircuitRow.column "COL_PENDING_VALUE_BEFORE" i)) =
      ((List.range 4).map fun i => word w (CircuitRow.column "COL_PENDING_VALUE_AFTER" i))
    apply List.map_congr_left
    intro i hi
    exact (OutputRows.pending sel satisfied ⟨i, List.mem_range.mp hi⟩).symm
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
    fun h => (noCall h).elim]

end TraceRefinement.Proof
