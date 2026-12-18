import TraceRefinement.Proof.Basic
import TraceRefinement.Spec.BeginExecution

open StarstreamCircuit lean_bridge CircuitRow
open ProtogaLattice.Protocols.Memory.MemoryTrace (Replay)
open PGLApplication (F)
open ResourceRows (resourceSlots)

namespace TraceRefinement.Proof

set_option maxRecDepth 8192

/-- Quint uses truncating division. On packed input IDs it recovers the
same index and tag as the circuit encoding. -/
private theorem decodeInput {id : Int} (lo : 0 ≤ id) (hi : id < 2^32) :
    «starstream::decode_entry_resource» id =
      if id % 4 = 1 then some (.Utxo (id / 4))
      else if id % 4 = 2 then some (.Token (id / 4)) else none := by
  have valid : «starstream::is_u32» id = true :=
    Bool.and_eq_true_iff.mpr ⟨decide_eq_true lo, decide_eq_true hi⟩
  simp only [«starstream::decode_entry_resource», valid, Bool.not_true, Bool.false_eq_true, ↓reduceIte,
    Quint.Int.mod, Quint.Int.div, Int.tdiv_eq_ediv_of_nonneg lo, Int.tmod_eq_emod_of_nonneg lo,
    decide_eq_true_eq]
  rfl

private theorem inputSlot {w m s} (rep : Represents (registers (circuit.stateIn w)) m s)
    (entry : EntryIds w) (j : Fin resourceSlots) :
    loadedEntry s (entryResourceId w j) ∧
    ((«starstream::decode_entry_resource» (entryResourceId w j)).map coroutineCode).getD 0 = entryResourceId w j := by
  obtain ⟨hi, slot⟩ := entry.loaded j
  have utxo : word w (column "COL_NEXT_UTXO_ID_BEFORE") = s.state.next_utxo_id := rep.nextUtxo
  have token : word w (column "COL_NEXT_TOKEN_ID_BEFORE") = s.state.next_token_id := rep.tokens.allocator
  rw [utxo, token] at slot
  unfold loadedEntry
  rw [decodeInput (id := entryResourceId w j) (Int.natCast_nonneg _) hi]
  rcases slot with empty | ⟨i, lo, lt, eq⟩ | ⟨i, lo, lt, eq⟩
  · rw [empty]; exact ⟨rfl, rfl⟩
  · change entryResourceId w j = 4 * i + 1 at eq
    rw [ite_eq_left (by omega), show entryResourceId w j / 4 = i by omega]
    exact ⟨decide_eq_true lt, eq.symm⟩
  · change entryResourceId w j = 4 * i + 2 at eq
    rw [ite_eq_right (by omega), ite_eq_left (by omega), show entryResourceId w j / 4 = i by omega]
    exact ⟨decide_eq_true lt, eq.symm⟩

/-- Begin execution in the fresh entry coordinator with the input IDs from
the transaction, without a resolver lookup or an instance RAM push. -/
theorem advanceBeginExecution {events : EventSet} {w m f s} (sel : ExecutionRows.Selected .beginExecution w)
    (satisfied : circuit.Sat w) (replay : Replay m (circuit.events w) f)
    (rep : Represents (registers (circuit.stateIn w)) m s) (wf : WellFormed s)
    (available : RowAvailable events w) (entry : EntryIds w) :
    ∃ t, MatchingStep events w s t ∧ Represents (registers (circuit.stateOut w)) f t ∧
      t.state.tx_signers = s.state.tx_signers := by
  obtain ⟨before, txOut, ready, noFrames, phaseOut, headOut, depthOut⟩ := ExecutionRows.beginState sel satisfied
  have loading : s.state.tx_phase = .Loading := by
    have eq := before.symm.trans rep.txPhase
    revert eq; cases s.state.tx_phase <;> decide
  have abi : lastInputHasAbi s = true := by
    have flag := ready.symm.trans (rep.lastInput before)
    split at flag
    · assumption
    · contradiction
  let script := Operands.eventIdentity w
  let arguments := Operands.arguments w
  let t := afterBeginExecution s script arguments (entryResourceIds w)
  have saved := programFrames (by decide) sel satisfied replay rep arguments (some script)
  have slot := inputSlot rep entry
  have loaded : ∀ id ∈ entryResourceIds w, loadedEntry s id := by
    intro id mem
    obtain ⟨i, hi, rfl⟩ := List.mem_map.mp mem
    exact (slot ⟨i, List.mem_range.mp hi⟩).1
  have step := beginExecutionStep s script arguments (entryResourceIds w) (Operands.validArguments w)
    loading abi (by simpa only [entryResourceIds, Quint.List.length, List.length_map, List.length_range] using resourceSlotsEq)
    loaded (available _ sel.active)
  refine ⟨t, matchingStepOfBranch .beginExecution sel.active rfl step, ?_, rfl⟩
  obtain ⟨_, _, _, stack, head, depth, arenaLength, parentMap, ctx, _, _, nextCoord, nextUtxo, _,
    resources, counts, stamps, tokens, _, _, scan, ordinals⟩ := rep
  rw [registersIn] at stack head depth arenaLength ctx nextCoord nextUtxo resources stamps tokens
  replace ctx : DispatchContext (EffectDictionary.length w) m s := ctx
  obtain ⟨fresh, advance⟩ := ExecutionRows.coordinatorTarget (by decide) sel satisfied
  have target : word w ResourceRows.callTarget = coroutineCode (.Coord s.state.next_coordinator_id) :=
    fresh.trans ((congrArg (fun i => 4 * i) nextCoord).trans (Int.add_zero _).symm)
  have parents := BoundaryReplay.parentUnwritten sel (by decide) replay
  have pushing : ExecutionRows.Opcode.beginExecution.pushes = true := rfl
  constructor <;> try first | rw [registersOut] | rw [parents]
  case abiMethods => exact ordinals.keep (by decide) sel satisfied replay rfl
  case output => exact outputStable (by decide) sel satisfied scan rfl rfl rfl
  case lastInput => exact lastInputRunning txOut
  · exact txOut
  · exact (ExecutionRows.transferTarget (by decide) sel satisfied).trans target
  · exact phaseOut
  · change word w (CircuitRow.column "COL_CALL_SP_AFTER") = _
    simpa [t, afterBeginExecution, «starstream::enter_fresh_coordinator», Quint.List.length] using
      (ExecutionRows.pushStack pushing sel satisfied).trans (congrArg (·+1) stack)
  · exact headOut.trans head
  · exact depthOut.trans (depth.trans (wf.loading loading).2.2)
  · exact (ExecutionRows.arenaStable (by decide) sel satisfied).trans arenaLength
  · exact parentMap
  · exact .cast (EffectDictionary.lengthPreserved satisfied)
      (contextKeepGuest (by decide) (by decide) sel replay ctx rfl (fun h => by cases h))
  · exact saved
  · exact fun h => by rcases h with h | h <;> cases h
  · exact advance.trans (congrArg (·+1) nextCoord)
  · exact (ExecutionRows.nextUtxoStable (by decide) sel satisfied).trans nextUtxo
  · exact fun h => by cases h
  · have empty : s.state.call_stack = [] := by
      have length := noFrames.symm.trans stack
      simpa [Quint.List.length] using length.symm
    have instances : s.state.instance_stack = [] := by
      simpa [empty, calls] using wf.instances.count.symm
    refine resources.beginExecution (t := t) sel satisfied replay loading rfl ?_ rfl
    change s.state.instance_stack ++ [.Coord s.state.next_coordinator_id] = _
    rw [instances]; rfl
  · exact counts.keep (by decide) sel satisfied replay rfl rfl
  · exact stamps.keep (by decide) sel satisfied replay rfl rfl
  · exact tokens.keep (by decide) sel satisfied replay rfl rfl rfl
  · intro _
    refine ⟨pendingCoordinator (by decide) sel satisfied s t rfl, ?_⟩
    change entryResourceIds w = ((entryResourceIds w).map «starstream::decode_entry_resource»).map
      (fun id => (id.map coroutineCode).getD 0)
    simp only [entryResourceIds, List.map_map, Function.comp_def]
    apply List.map_congr_left
    intro i hi
    exact (slot ⟨i, List.mem_range.mp hi⟩).2.symm

end TraceRefinement.Proof
