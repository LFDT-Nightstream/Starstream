import TraceRefinement.Circuit.StorageRows
import TraceRefinement.Proof.Basic
import TraceRefinement.Circuit.FrameMemory
import TraceRefinement.Circuit.EffectMemory

open Veil StarstreamCircuit lean_bridge
open ProtogaLattice.Protocols.Memory.MemoryTrace (Replay)
open CircuitRow (word)
open PGLApplication (F)

namespace TraceRefinement.Proof

set_option maxRecDepth 8192

/-- Both operations leave the UTXO in registration. Yield starts a fresh ABI,
whereas RegisterMethod appends to the current one, including repeated methods. -/
theorem advanceRegistration {events : EventSet} {op : ExecutionRows.Opcode} {w m f s}
    (which : op = .yieldBegin ∨ op = .registerMethod) (sel : ExecutionRows.Selected op w)
    (satisfied : circuit.Sat w) (replay : Replay m (circuit.events w) f)
    (rep : Represents (registers (circuit.stateIn w)) m s) (wf : WellFormed s) (available : RowAvailable events w) :
    ∃ t, MatchingStep events w s t ∧ Represents (registers (circuit.stateOut w)) f t ∧
      t.state.tx_signers = s.state.tx_signers := by
  obtain ⟨tx, curr, phase, stack, head, depth, arenaLength, parentMap, ctx, frames, _, nextCoord, nextUtxo, _,
    resources, counts, stamps, tokens, _, _, scan, ordinals⟩ := rep
  rw [registersIn] at tx curr phase stack head depth arenaLength ctx nextCoord nextUtxo resources stamps tokens
  replace ctx : DispatchContext (EffectDictionary.length w) m s := ctx
  have exec : op.isExecution = true := by rcases which with rfl | rfl <;> decide
  have running := ExecutionRows.rowRunning sel satisfied exec
  have txPhase : s.state.tx_phase = .Running := by
    have eq := running.1.symm.trans tx
    revert eq; cases s.state.tx_phase <;> decide
  have nonempty : 0 < Quint.List.length s.state.call_stack := stack ▸ ExecutionRows.rowStackPositive sel satisfied exec
  let t := if op = .yieldBegin then afterYieldBegin s else afterRegisterMethod s (Operands.eventIdentity w)
  have step : MatchingStep events w s t ∧ MethodCounts f t ∧
      AbiMethods (word w (CircuitRow.column "COL_METHOD_DICTIONARY_LEN_AFTER")) f t ∧
      MethodMembership (word w (CircuitRow.column "COL_METHOD_DICTIONARY_LEN_AFTER")) f t ∧
      circuit.env w (CircuitRow.column "COL_CURR_PHASE_AFTER") = 3 ∧
      word w (CircuitRow.column "COL_EFFECT_HEAD_AFTER") = word w (CircuitRow.column "COL_EFFECT_HEAD_BEFORE") ∧
      word w (CircuitRow.column "COL_EFFECT_DEPTH_AFTER") = word w (CircuitRow.column "COL_EFFECT_DEPTH_BEFORE") := by
    rcases which with rfl | rfl
    · obtain ⟨phaseIn, phaseOut, balancedRow, headOut, depthOut⟩ := ExecutionRows.yieldPhase sel satisfied
      have executing : s.state.curr_cid_phase = .Executing := by
        have eq : phaseCode s.state.curr_cid_phase = 0 :=
          phase.symm.trans (congrArg (fun x : F => (x.val : Int)) phaseIn)
        revert eq; cases s.state.curr_cid_phase <;> decide
      have balanced : s.state.effect_local_depth = 0 :=
        depth.symm.trans (congrArg (fun x : F => (x.val : Int)) balancedRow)
      obtain ⟨⟨i, utxo⟩, reset⟩ := counts.reset sel satisfied replay curr
      have allowed : Allowed s .YieldBegin := by
        simp [Allowed, action_allowed, FieldRepresentation.get, getFrom, txPhase, utxo, executing, nonempty]
      exact ⟨matchingStepOfBranch .yieldBegin sel.active rfl
        (yieldBeginStep s allowed balanced (by rw [utxo]; rfl) (available _ sel.active)), reset,
        ordinals.clear (by decide) sel satisfied replay rfl, stamps.reset wf sel satisfied replay curr, phaseOut, headOut, depthOut⟩
    · obtain ⟨phaseIn, phaseOut, headOut, depthOut⟩ := ExecutionRows.registerPhase sel satisfied
      have registering : s.state.curr_cid_phase = .ConstructorExecuting ∨ s.state.curr_cid_phase = .Registering := by
        have code : phaseCode s.state.curr_cid_phase = 1 ∨ phaseCode s.state.curr_cid_phase = 3 := by
          rw [← phase]; exact phaseIn
        revert code; cases s.state.curr_cid_phase <;> decide
      have utxo : s.state.curr = .Utxo (word w MethodMemory.index) :=
        coroutineCode_injective (curr.symm.trans (MethodMemory.currentUtxo (by decide) sel satisfied))
      have enabled := wf.enabled.curr _ utxo
      obtain ⟨room, updated⟩ := counts.append (t := afterRegisterMethod s (Operands.eventIdentity w))
        wf (by decide) sel satisfied replay utxo enabled rfl rfl
      have allowed : Allowed s .RegisterMethod := by
        rcases registering with h | h <;>
          simp [Allowed, action_allowed, FieldRepresentation.get, getFrom, txPhase, utxo, h, nonempty]
      exact ⟨matchingStepOfBranch .registerMethod sel.active rfl
        (registerMethodStep s _ allowed (by rw [utxo]; rfl) room (available _ sel.active)),
        updated, ordinals.append counts wf (by decide) sel satisfied replay utxo enabled rfl,
        stamps.append wf (by decide) sel satisfied replay utxo enabled rfl rfl, phaseOut, headOut, depthOut⟩
  obtain ⟨matched, countsOut, ordinalsOut, stampsOut, phaseOut, headOut, depthOut⟩ := step
  refine ⟨t, matched, ?_, by rcases which with rfl | rfl <;> rfl⟩
  have parents := BoundaryReplay.parentUnwritten sel (by rcases which with rfl | rfl <;> decide) replay
  rcases which with rfl | rfl <;> (
    constructor <;> try first | rw [registersOut] | rw [parents]
    case abiMethods => exact ordinalsOut
    case output => exact outputStable (by decide) sel satisfied scan rfl rfl rfl
    case lastInput => exact lastInputRunning running.2
    exacts [
      running.2.trans (running.1.symm.trans tx),
      (ExecutionRows.rowCurrPreserved (by decide) sel satisfied).trans curr,
      congrArg (fun x : F => (x.val : Int)) phaseOut,
      (ExecutionRows.stackStable (by decide) sel satisfied).trans stack,
      headOut.trans head, depthOut.trans depth,
      (ExecutionRows.arenaStable (by decide) sel satisfied).trans arenaLength, parentMap,
      .cast (EffectDictionary.lengthPreserved satisfied)
        (contextKeepGuest (by decide) (by decide) sel replay ctx rfl (fun h => by cases h)),
      frames.keep (FrameMemory.stable (by decide) sel satisfied replay),
      fun h => (by rcases h with h | h <;> cases h),
      (ExecutionRows.nextCoordStable (by decide) sel satisfied).trans nextCoord,
      (ExecutionRows.nextUtxoStable (by decide) sel satisfied).trans nextUtxo,
      fun h => (by cases h),
      resources.keep (by decide) sel satisfied replay rfl rfl rfl,
      countsOut, stampsOut, tokens.keep (by decide) sel satisfied replay rfl rfl rfl,
      fun h => (by cases h)])

/-- Preloading targets the last input, independently of the current coroutine. -/
theorem advancePreloadMethod {events : EventSet} {w m f s} (sel : ExecutionRows.Selected .preloadMethod w)
    (satisfied : circuit.Sat w) (replay : Replay m (circuit.events w) f)
    (rep : Represents (registers (circuit.stateIn w)) m s) (wf : WellFormed s) (available : RowAvailable events w) :
    ∃ t, MatchingStep events w s t ∧ Represents (registers (circuit.stateOut w)) f t ∧
      t.state.tx_signers = s.state.tx_signers := by
  obtain ⟨tx, curr, phase, stack, head, depth, arenaLength, parentMap, ctx, frames, _, nextCoord, nextUtxo, _,
    resources, counts, stamps, tokens, _, _, scan, ordinals⟩ := rep
  rw [registersIn] at tx curr phase stack head depth arenaLength ctx nextCoord nextUtxo resources stamps tokens
  replace ctx : DispatchContext (EffectDictionary.length w) m s := ctx
  obtain ⟨before, noTokens, txOut, phaseOut, headOut, depthOut⟩ := MethodMemory.preloadState sel satisfied
  have loading : s.state.tx_phase = .Loading := by
    have eq := before.symm.trans tx
    revert eq; cases s.state.tx_phase <;> decide
  have executing := (wf.loading loading).1
  have idx := nextUtxo.symm.trans (MethodMemory.preloadIndex sel satisfied)
  have nonneg : 0 ≤ word w MethodMemory.index := Int.natCast_nonneg _
  have positive : 0 < s.state.next_utxo_id := by omega
  have utxo : CoroutineId.Utxo (s.state.next_utxo_id - 1) = .Utxo (word w MethodMemory.index) := by
    rw [idx, Int.add_sub_cancel]
  have enabled := wf.allocatedUtxo (s.state.next_utxo_id - 1) (by omega) (by omega)
  let t := afterPreloadMethod s (Operands.eventIdentity w)
  obtain ⟨room, updated⟩ := counts.append (t := t) wf (by decide) sel satisfied replay utxo enabled rfl rfl
  have step := preloadMethodStep s (Operands.eventIdentity w) loading (tokens.allocator.symm.trans noTokens)
    positive room (available _ sel.active)
  refine ⟨t, matchingStepOfBranch .preloadMethod sel.active rfl step, ?_, rfl⟩
  have parents := BoundaryReplay.parentUnwritten sel (by decide) replay
  have live : t.state.curr_cid_phase = .Executing := executing
  constructor <;> try first | rw [registersOut] | rw [parents]
  case abiMethods => exact ordinals.append counts wf (by decide) sel satisfied replay utxo enabled rfl
  case output => exact outputStable (by decide) sel satisfied scan rfl rfl rfl
  case lastInput =>
    intro _
    rw [show lastInputHasAbi t = true from abiAfterPreload s _, ite_eq_left rfl]
    exact StorageRows.preloadAbi sel satisfied
  exacts [
    txOut.trans tx, (ExecutionRows.rowCurrPreserved (by decide) sel satisfied).trans curr, phaseOut.trans phase,
    (ExecutionRows.stackStable (by decide) sel satisfied).trans stack, headOut.trans head, depthOut.trans depth,
    (ExecutionRows.arenaStable (by decide) sel satisfied).trans arenaLength, parentMap,
    .cast (EffectDictionary.lengthPreserved satisfied)
      (contextKeepGuest (by decide) (by decide) sel replay ctx rfl (by rw [live]; decide)),
    frames.keep (FrameMemory.stable (by decide) sel satisfied replay),
    by rw [live]; simp,
    (ExecutionRows.nextCoordStable (by decide) sel satisfied).trans nextCoord,
    (ExecutionRows.nextUtxoStable (by decide) sel satisfied).trans nextUtxo,
    by rw [live]; simp,
    resources.keep (by decide) sel satisfied replay rfl rfl rfl,
    updated, stamps.append wf (by decide) sel satisfied replay utxo enabled rfl rfl,
    tokens.keep (by decide) sel satisfied replay rfl rfl rfl,
    by rw [live]; simp]

end TraceRefinement.Proof
