import TraceRefinement.Proof.Basic
import TraceRefinement.Circuit.FrameMemory
import TraceRefinement.Circuit.EffectMemory

open Veil StarstreamCircuit lean_bridge
open ProtogaLattice.Protocols.Memory.MemoryTrace (Replay)
open CircuitRow (word)
open PGLApplication (F)

namespace TraceRefinement.Proof

set_option maxRecDepth 8192

/-- Attach claims a detached token, saves the coordinator and gives the token the turn.
The pending owner ID is for the callback's resolver binding. Quint's frame carries unit. -/
theorem advanceAttach {events : EventSet} {w m f s} (sel : ExecutionRows.Selected .attach w)
    (satisfied : circuit.Sat w) (replay : Replay m (circuit.events w) f)
    (rep : Represents (registers (circuit.stateIn w)) m s) (available : RowAvailable events w) :
    ∃ t, MatchingStep events w s t ∧ Represents (registers (circuit.stateOut w)) f t ∧
      t.state.tx_signers = s.state.tx_signers := by
  obtain ⟨running, coord, _, allowed, _⟩ := scriptCallGuard (by decide) sel satisfied rep
  have saved := programFrames (by decide) sel satisfied replay rep «starstream::UNIT_VALUE» none
  obtain ⟨tx, curr, phase, stack, head, depth, arenaLength, parentMap, ctx, frames, _, nextCoord, nextUtxo, _, resources, counts, stamps, tokens, _, _, scan, ordinals⟩ := rep
  rw [registersIn] at tx curr phase stack head depth arenaLength ctx nextCoord nextUtxo resources stamps tokens
  replace ctx : DispatchContext (EffectDictionary.length w) m s := ctx
  obtain ⟨receiver, dest, target, owner, ⟨i, isToken⟩, ⟨j, isUtxo⟩⟩ :=
    resources.attach sel satisfied replay curr
  obtain ⟨detached, owned⟩ := tokens.attach sel satisfied replay target owner isToken isUtxo
  let token := word w ResourceRows.handle
  let destination := word w ResourceRows.secondHandle
  let t := afterAttach s token destination
  refine ⟨t, matchingStepOfBranch .attach sel.active rfl
    (attachStep s token destination allowed coord receiver dest isToken isUtxo detached
      (available _ sel.active)), ?_, rfl⟩
  obtain ⟨_, phaseOut, depthOut, headOut⟩ := ExecutionRows.scriptCallPhase (by decide) sel satisfied
  have parents := BoundaryReplay.parentUnwritten sel (by decide) replay
  have pushing : ExecutionRows.Opcode.attach.pushes = true := rfl
  constructor <;> try first | rw [registersOut] | rw [parents]
  case abiMethods => exact ordinals.keep (by decide) sel satisfied replay rfl
  case output => exact outputStable (by decide) sel satisfied scan rfl rfl rfl
  case lastInput => exact lastInputRunning (ExecutionRows.rowRunning sel satisfied (by decide)).2
  · have run := ExecutionRows.rowRunning sel satisfied (by decide)
    exact run.2.trans (run.1.symm.trans tx)
  · exact (ExecutionRows.transferTarget (by decide) sel satisfied).trans target
  · exact congrArg (fun x : F => (x.val : Int)) phaseOut
  · change word w (CircuitRow.column "COL_CALL_SP_AFTER") = _
    simpa [t, afterAttach, Quint.List.length] using
      (ExecutionRows.pushStack pushing sel satisfied).trans (congrArg (·+1) stack)
  · exact headOut.trans head
  · exact congrArg (fun x : F => (x.val : Int)) depthOut
  · exact (ExecutionRows.arenaStable (by decide) sel satisfied).trans arenaLength
  · exact parentMap
  · exact .cast (EffectDictionary.lengthPreserved satisfied)
      (contextKeepGuest (by decide) (by decide) sel replay ctx rfl (fun h => by cases h))
  · exact saved
  · exact fun h => by rcases h with h | h <;> cases h
  · exact (ExecutionRows.nextCoordStable (by decide) sel satisfied).trans nextCoord
  · exact (ExecutionRows.nextUtxoStable (by decide) sel satisfied).trans nextUtxo
  · exact fun h => by cases h
  · exact resources.push (by decide) sel satisfied replay running target rfl rfl rfl
  · exact counts.keep (by decide) sel satisfied replay rfl rfl
  · exact stamps.keep (by decide) sel satisfied replay rfl rfl
  · exact owned
  · intro _
    have tokenTurn : t.state.curr = .Token i := isToken
    rw [tokenTurn]
    change some (word w (CircuitRow.column "COL_PENDING_VALUE_AFTER")) =
      some (coroutineCode (Quint.Map.get t.state.token_owners (.Token i)))
    rw [← tokenTurn]
    simpa [t, afterAttach, destination] using
      congrArg some ((ResourceRows.attachBinding sel satisfied).2.2.trans owner)

/-- Enter the callback after checking the token type and binding the owner's handle. -/
theorem advanceEnterAttach {events : EventSet} {w m f s} (sel : ExecutionRows.Selected .enterAttach w)
    (satisfied : circuit.Sat w) (replay : Replay m (circuit.events w) f)
    (rep : Represents (registers (circuit.stateIn w)) m s) (wf : WellFormed s) (available : RowAvailable events w) :
    ∃ t, MatchingStep events w s t ∧ Represents (registers (circuit.stateOut w)) f t ∧
      t.state.tx_signers = s.state.tx_signers := by
  obtain ⟨tx, curr, phase, stack, head, depth, arenaLength, parentMap, ctx, frames, _, nextCoord, nextUtxo, _, resources, counts, stamps,
    tokens, attachment, _, scan, ordinals⟩ := rep
  rw [registersIn] at tx curr phase stack head depth arenaLength ctx nextCoord nextUtxo resources stamps tokens attachment
  replace ctx : DispatchContext (EffectDictionary.length w) m s := ctx
  have running := ExecutionRows.rowRunning sel satisfied (by decide)
  have txPhase : s.state.tx_phase = .Running := by
    have eq := running.1.symm.trans tx
    revert eq; cases s.state.tx_phase <;> decide
  obtain ⟨phaseIn, phaseOut, headOut, depthOut⟩ := ExecutionRows.programEntryPhase (by decide) sel satisfied
  have entering : s.state.curr_cid_phase = .CallEnterPending := by
    have eq : phaseCode s.state.curr_cid_phase = 7 :=
      phase.symm.trans (congrArg (fun x : F => (x.val : Int)) phaseIn)
    revert eq; cases s.state.curr_cid_phase <;> decide
  obtain ⟨i, code⟩ := ExecutionRows.tokenEntry (Or.inr rfl) sel satisfied
  have token : s.state.curr = .Token i := coroutineCode_injective (curr.symm.trans code)
  have nonempty : 0 < Quint.List.length s.state.call_stack := stack ▸ ExecutionRows.rowStackPositive sel satisfied (by decide)
  have allowed : Allowed s .EnterCall := by
    simp [Allowed, action_allowed, FieldRepresentation.get, getFrom, token, entering, txPhase, nonempty]
  -- The owner lookup is totalized in Lean. Its domain still matters for Quint replay.
  obtain ⟨_owned, typed, owner, _⟩ := wf.attachment entering i token
  have read := ResourceMemory.readTokenType sel satisfied replay
  change word w (CircuitRow.column "COL_CURR_BEFORE") = coroutineCode s.state.curr at curr
  rw [curr] at read
  have typeId := (tokens.tokenTypes _ typed _ read).symm
  have pending : word w (CircuitRow.column "COL_PENDING_VALUE_BEFORE") =
      coroutineCode (Quint.Map.get s.state.token_owners s.state.curr) :=
    by
      have pending := attachment entering
      rw [token] at pending ⊢
      exact Option.some.inj pending
  obtain ⟨fresh, bindings⟩ := resources.enterAttach sel satisfied replay curr owner pending
  let destination := word w ResourceRows.handle
  let id := word w ResourceRows.tokenTypeId
  refine ⟨afterEnterAttach s destination id, matchingStepOfBranch .enterAttach sel.active rfl
    (enterAttachStep s destination id allowed token typeId fresh (available _ sel.active)), ?_, rfl⟩
  have parents := BoundaryReplay.parentUnwritten sel (by decide) replay
  constructor <;> try first | rw [registersOut] | rw [parents]
  case abiMethods => exact ordinals.keep (by decide) sel satisfied replay rfl
  case output => exact outputStable (by decide) sel satisfied scan rfl rfl rfl
  case lastInput => exact lastInputRunning running.2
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
  · exact (ExecutionRows.nextCoordStable (by decide) sel satisfied).trans nextCoord
  · exact (ExecutionRows.nextUtxoStable (by decide) sel satisfied).trans nextUtxo
  · exact fun h => by cases h
  · exact bindings
  · exact counts.keep (by decide) sel satisfied replay rfl rfl
  · exact stamps.keep (by decide) sel satisfied replay rfl rfl
  · exact tokens.keep (by decide) sel satisfied replay rfl rfl rfl
  · exact fun h => by cases h

end TraceRefinement.Proof
