import TraceRefinement.Proof.Basic
import TraceRefinement.Circuit.FrameMemory
import TraceRefinement.Circuit.EffectMemory

open StarstreamCircuit lean_bridge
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
  obtain ⟨running, coord, _, allowed⟩ := scriptCallGuard (by decide) sel satisfied rep
  obtain ⟨tx, curr, phase, stack, head, depth, arenaLength, parentMap, ctx, frames, _, nextUtxo, _, resources, tokens, _⟩ := rep
  rw [registersIn] at tx curr phase stack head depth arenaLength ctx nextUtxo resources tokens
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
  · have run := ExecutionRows.rowRunning sel satisfied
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
  · have saves := ExecutionRows.pushSaves pushing sel satisfied
    have address : word w FrameMemory.frame = (s.state.call_stack.length : Int) :=
      (ExecutionRows.writeFrameAddress pushing sel satisfied).trans stack
    have writes := FrameMemory.pushWrites pushing sel satisfied replay
    rw [address] at writes
    obtain ⟨plain, flag⟩ := ExecutionRows.attachFrame sel satisfied
    have effectCell : word w FrameMemory.isEffect = 0 := congrArg (fun x : F => (x.val : Int)) plain
    have ctorCell : word w FrameMemory.constructor = 0 := congrArg (fun x : F => (x.val : Int)) flag
    exact frames.push _ writes ⟨curr,
      ⟨fun on => (by rw [effectCell] at on; cases on), fun kind => (by cases kind)⟩,
      ⟨fun on => (by rw [ctorCell] at on; cases on), fun kind => (by cases kind)⟩,
      saves.1.trans phase, saves.2.1.trans head, saves.2.2.trans depth⟩
  · exact fun h => by rcases h with h | h <;> cases h
  · exact (ExecutionRows.nextUtxoStable (by decide) sel satisfied).trans nextUtxo
  · exact fun h => by cases h
  · exact resources.push (by decide) sel satisfied replay running target rfl rfl
  · exact owned
  · intro _ _ _
    change some (word w (CircuitRow.column "COL_PENDING_VALUE_AFTER")) =
      some (coroutineCode (Quint.Map.get t.state.token_owners t.state.curr))
    simpa [t, afterAttach, destination] using
      congrArg some ((ResourceRows.attachBinding sel satisfied).2.2.trans owner)

end TraceRefinement.Proof
