import TraceRefinement.Proof.Basic
import TraceRefinement.Circuit.EffectMemory

open StarstreamCircuit lean_bridge
open ProtogaLattice.Protocols.Memory.MemoryTrace (Replay)
open CircuitRow (word)
open PGLApplication (F)

namespace TraceRefinement.Proof

set_option maxRecDepth 8192

/-- The load bit selects which allocator advances and which Quint input is appended. -/
theorem advanceStorage {events : EventSet} {w m f s} (sel : ExecutionRows.Selected .setStorage w)
    (satisfied : circuit.Sat w) (replay : Replay m (circuit.events w) f)
    (rep : Represents (registers (circuit.stateIn w)) m s) (wf : WellFormed s) (available : RowAvailable events w) :
    ∃ t, MatchingStep events w s t ∧ Represents (registers (circuit.stateOut w)) f t ∧
      t.state.tx_signers = s.state.tx_signers := by
  obtain ⟨tx, curr, phase, stack, head, depth, arenaLength, parentMap, ctx, frames, _, nextCoord, nextUtxo, _,
    resources, counts, stamps, tokens, _, abi, scan, ordinals⟩ := rep
  rw [registersIn] at tx curr phase stack head depth arenaLength ctx nextCoord nextUtxo resources stamps tokens abi
  replace ctx : DispatchContext (EffectDictionary.length w) m s := ctx
  obtain ⟨before, txOut, phaseOut, headOut, depthOut⟩ := StorageRows.loading sel satisfied
  have loading : s.state.tx_phase = .Loading := by
    have eq := before.symm.trans tx
    revert eq; cases s.state.tx_phase <;> decide
  have executing := (wf.loading loading).1
  have parents := BoundaryReplay.parentUnwritten sel (by decide) replay
  have flag : word w StorageRows.abiBefore = if lastInputHasAbi s then 1 else 0 := abi before
  have next := (StorageRows.allocators sel satisfied).1
  change word w (CircuitRow.column "COL_NEXT_UTXO_ID_BEFORE") = _ at nextUtxo
  rw [nextUtxo] at next
  have event := available _ sel.active
  rcases StorageRows.kind sel satisfied with ⟨on, off⟩ | ⟨off, on⟩
  case' inl =>
    have load : word w StorageRows.utxo = 1 := congrArg (fun x : F => (x.val : Int)) on
    obtain ⟨noTokens, ready, cleared⟩ := StorageRows.utxoInput sel satisfied on
    have hasAbi : lastInputHasAbi s = true := by
      rw [ready] at flag
      split at flag
      · assumption
      · contradiction
    let t := afterSetStorage s (Operands.arguments w)
    have observed : rowEvent w .setStorage = t.last_event := ite_eq_left load
    rw [observed] at event
    have step := setStorageStep s _ loading (tokens.allocator.symm.trans noTokens) hasAbi (Operands.validArguments w) event
    refine ⟨t, matchingStepOfBranch .setStorage sel.active observed step, ?_, rfl⟩
    have live : t.state.curr_cid_phase = .Executing := executing
    constructor <;> try first | rw [registersOut] | rw [parents]
    case nextUtxo => rw [load] at next; exact next
    case methodCounts => exact counts.allocateUtxo (by decide) sel satisfied replay rfl rfl
    case membership => exact stamps.allocateUtxo (by decide) sel satisfied replay rfl rfl
    case tokens => exact tokens.loadUtxo sel satisfied replay off _
    case abiMethods => exact ordinals.clear (by decide) sel satisfied replay rfl
    case output => exact outputStable (by decide) sel satisfied scan rfl rfl rfl
    case lastInput =>
      have nonneg : 0 ≤ s.state.next_utxo_id := by rw [← nextUtxo]; exact Int.natCast_nonneg _
      intro _
      rw [show lastInputHasAbi t = false from abiAfterLoad s _ nonneg, ite_eq_right (by decide)]
      exact cleared
  case' inr =>
    have load : word w StorageRows.utxo = 0 := congrArg (fun x : F => (x.val : Int)) off
    let t := afterSetTokenStorage s (Operands.arguments w) (word w ResourceRows.tokenTypeId)
    have observed : rowEvent w .setStorage = t.last_event := ite_eq_right (show word w StorageRows.utxo ≠ 1 by rw [load]; decide)
    rw [observed] at event
    have step := setTokenStorageStep s _ _ loading (Operands.validArguments w) event
    refine ⟨t, matchingStepOfBranch .setStorage sel.active observed step, ?_, rfl⟩
    have live : t.state.curr_cid_phase = .Executing := executing
    constructor <;> try first | rw [registersOut] | rw [parents]
    case nextUtxo => rw [load, Int.add_zero] at next; exact next
    case methodCounts => exact counts.keep (by decide) sel satisfied replay rfl rfl
    case membership => exact stamps.keep (by decide) sel satisfied replay rfl rfl
    case tokens => exact tokens.loadToken sel satisfied replay on _
    case abiMethods => exact ordinals.keep (by decide) sel satisfied replay rfl
    case output => exact outputStable (by decide) sel satisfied scan rfl rfl rfl
    case lastInput => exact fun _ => (StorageRows.tokenAbi sel satisfied on).trans flag
  case inl.txPhase | inr.txPhase => exact txOut.trans tx
  case inl.curr | inr.curr => exact (ExecutionRows.rowCurrPreserved (by decide) sel satisfied).trans curr
  case inl.currPhase | inr.currPhase => exact phaseOut.trans phase
  case inl.stack | inr.stack => exact (ExecutionRows.stackStable (by decide) sel satisfied).trans stack
  case inl.head | inr.head => exact headOut.trans head
  case inl.depth | inr.depth => exact depthOut.trans depth
  case inl.arenaLength | inr.arenaLength => exact (ExecutionRows.arenaStable (by decide) sel satisfied).trans arenaLength
  case inl.parents | inr.parents => exact parentMap
  case inl.dispatch | inr.dispatch =>
    exact .cast (EffectDictionary.lengthPreserved satisfied)
      (contextKeepGuest (by decide) (by decide) sel replay ctx rfl (by rw [live]; decide))
  case inl.frames | inr.frames => exact frames.keep (FrameMemory.stable (by decide) sel satisfied replay)
  case inl.nextCoord | inr.nextCoord => exact (ExecutionRows.nextCoordStable (by decide) sel satisfied).trans nextCoord
  case inl.resources | inr.resources => exact resources.keep (by decide) sel satisfied replay rfl rfl rfl
  all_goals rw [live]; simp

end TraceRefinement.Proof
