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
theorem advanceRegistration {events : EventSet} {op w m f s} (which : MethodMemory.changesCount op)
    (sel : ExecutionRows.Selected op w)
    (satisfied : circuit.Sat w) (replay : Replay m (circuit.events w) f)
    (rep : Represents (registers (circuit.stateIn w)) m s) (wf : WellFormed s) (available : RowAvailable events w) :
    ∃ t, MatchingStep events w s t ∧ Represents (registers (circuit.stateOut w)) f t ∧
      t.state.tx_signers = s.state.tx_signers := by
  obtain ⟨tx, curr, phase, stack, head, depth, arenaLength, parentMap, ctx, frames, _, nextCoord, nextUtxo, _,
    resources, counts, stamps, tokens, _⟩ := rep
  rw [registersIn] at tx curr phase stack head depth arenaLength ctx nextCoord nextUtxo resources stamps tokens
  replace ctx : DispatchContext (EffectDictionary.length w) m s := ctx
  have running := ExecutionRows.rowRunning sel satisfied
  have txPhase : s.state.tx_phase = .Running := by
    have eq := running.1.symm.trans tx
    revert eq; cases s.state.tx_phase <;> decide
  have nonempty : 0 < Quint.List.length s.state.call_stack := stack ▸ ExecutionRows.rowStackPositive sel satisfied
  let t := if op = .yieldBegin then afterYieldBegin s else afterRegisterMethod s (Operands.eventIdentity w)
  have step : MatchingStep events w s t ∧ MethodCounts f t ∧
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
        stamps.reset wf sel satisfied replay curr, phaseOut, headOut, depthOut⟩
    · obtain ⟨phaseIn, phaseOut, headOut, depthOut⟩ := ExecutionRows.registerPhase sel satisfied
      have registering : s.state.curr_cid_phase = .ConstructorExecuting ∨ s.state.curr_cid_phase = .Registering := by
        have code : phaseCode s.state.curr_cid_phase = 1 ∨ phaseCode s.state.curr_cid_phase = 3 := by
          rw [← phase]; exact phaseIn
        revert code; cases s.state.curr_cid_phase <;> decide
      obtain ⟨⟨i, utxo⟩, room, updated⟩ := counts.register wf sel satisfied replay curr (Operands.eventIdentity w)
      have allowed : Allowed s .RegisterMethod := by
        rcases registering with h | h <;>
          simp [Allowed, action_allowed, FieldRepresentation.get, getFrom, txPhase, utxo, h, nonempty]
      exact ⟨matchingStepOfBranch .registerMethod sel.active rfl
        (registerMethodStep s _ allowed (by rw [utxo]; rfl) room (available _ sel.active)),
        updated, stamps.register wf sel satisfied replay curr, phaseOut, headOut, depthOut⟩
  obtain ⟨matched, countsOut, stampsOut, phaseOut, headOut, depthOut⟩ := step
  refine ⟨t, matched, ?_, by rcases which with rfl | rfl <;> rfl⟩
  have parents := BoundaryReplay.parentUnwritten sel (by rcases which with rfl | rfl <;> decide) replay
  rcases which with rfl | rfl <;> (
    constructor <;> try first | rw [registersOut] | rw [parents]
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

end TraceRefinement.Proof
