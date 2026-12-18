import TraceRefinement.Proof.Basic
import TraceRefinement.Proof.ResourceArguments
import TraceRefinement.Spec.Coordinator

open Veil StarstreamCircuit lean_bridge CircuitRow
open ProtogaLattice.Protocols.Memory.MemoryTrace (Replay)
open PGLApplication (F)
open ResourceRows (resourceSlots)

namespace TraceRefinement.Proof

set_option maxRecDepth 8192

/-- An active slot witnesses membership before Quint reads the resolver. Its ID
also supplies the pending register, including zero for an unused slot. -/
private theorem forwardArgument {w m f s} (sel : ExecutionRows.Selected .callCoordinator w)
    (satisfied : circuit.Sat w) (replay : Replay m (circuit.events w) f)
    (rep : Represents (registers (circuit.stateIn w)) m s) (i : Fin resourceSlots) :
    HeldArgument s (argument w i) ∧
    word w (column "COL_PENDING_RESOURCES_AFTER" i) =
      ((forwardedId s (argument w i)).map coroutineCode).getD 0 := by
  rw [CoordinatorRows.handoff sel satisfied]
  by_cases zero : CoordinatorRows.kind w i = 0
  · exact ⟨fun used => (used zero).elim, by
      rw [forwardedId, ite_eq_left (show (argument w i).kind = 0 from zero)]
      exact (CoordinatorRows.unused (Or.inl rfl) sel satisfied i zero).2⟩
  obtain ⟨on, q, packed⟩ := CoordinatorRows.usedArgument sel satisfied i zero
  have read := ResourceMemory.argumentRead sel satisfied replay i on
  have curr := rep.curr
  rw [registersIn] at curr
  change word w (column "COL_CURR_BEFORE") = _ at curr
  rw [curr] at read
  obtain ⟨member, value⟩ := rep.resources.resolver (handleKey s (argument w i).handle) _ read
  have range := CoordinatorRows.kindRange (Or.inl rfl) sel satisfied i
  have bound := member.mpr (by omega)
  have code : word w (ResourceRows.resourceId i) = coroutineCode (resolved s (argument w i).handle) := value bound
  refine ⟨fun _ => ⟨bound, ?_⟩, ?_⟩
  · change _ = CoordinatorRows.kind w i
    rw [code] at packed
    cases h : resolved s (argument w i).handle <;> rw [h] at packed <;>
      simp only [coroutineCode, Encoding.packCoroutine, Encoding.CoroutineKind.Coord,
        Encoding.CoroutineKind.Utxo, Encoding.CoroutineKind.Token] at packed
    · omega
    · change 1 = _; omega
    · change 2 = _; omega
  · rw [forwardedId, ite_eq_right (show (argument w i).kind ≠ 0 from zero)]
    exact code

/-- Call a fresh coordinator and forward the caller's resolved resource IDs. -/
theorem advanceCallCoordinator {events : EventSet} {w m f s} (sel : ExecutionRows.Selected .callCoordinator w)
    (satisfied : circuit.Sat w) (replay : Replay m (circuit.events w) f)
    (rep : Represents (registers (circuit.stateIn w)) m s) (available : RowAvailable events w) :
    ∃ t, MatchingStep events w s t ∧ Represents (registers (circuit.stateOut w)) f t ∧
      t.state.tx_signers = s.state.tx_signers := by
  obtain ⟨running, coord, _, _, allowed⟩ := scriptCallGuard (by decide) sel satisfied rep
  let script := Operands.eventIdentity w
  let arguments := Operands.arguments w
  have saved := programFrames (by decide) sel satisfied replay rep arguments (some script)
  have forwarded := forwardArgument sel satisfied replay rep
  have held : ∀ i ∈ Quint.List.indices (resourceArguments w),
      HeldArgument s (Quint.List.nth (resourceArguments w) i) := by
    intro i hi
    obtain ⟨j, rfl⟩ := indexOfArgument hi
    rw [argumentAt]
    exact (forwarded j).1
  let t := afterCallCoordinator s script arguments (resourceArguments w)
  refine ⟨t, matchingStepOfBranch .callCoordinator sel.active rfl
    (callCoordinatorStep s script arguments (resourceArguments w) allowed (Operands.validArguments w)
      (validResources (Or.inl rfl) sel satisfied) coord held (available _ sel.active)), ?_, rfl⟩
  obtain ⟨tx, curr, phase, stack, head, depth, arenaLength, parentMap, ctx, frames, _, nextCoord, nextUtxo, _, resources, counts, stamps, tokens, _, _, scan, ordinals⟩ := rep
  rw [registersIn] at tx curr phase stack head depth arenaLength ctx nextCoord nextUtxo resources stamps tokens
  replace ctx : DispatchContext (EffectDictionary.length w) m s := ctx
  obtain ⟨fresh, advance⟩ := ExecutionRows.coordinatorTarget (by decide) sel satisfied
  have target : word w ResourceRows.callTarget = coroutineCode (.Coord s.state.next_coordinator_id) :=
    fresh.trans ((congrArg (fun i => 4 * i) nextCoord).trans (Int.add_zero _).symm)
  obtain ⟨_, phaseOut, depthOut, headOut⟩ := ExecutionRows.scriptCallPhase (by decide) sel satisfied
  have parents := BoundaryReplay.parentUnwritten sel (by decide) replay
  have pushing : ExecutionRows.Opcode.callCoordinator.pushes = true := rfl
  constructor <;> try first | rw [registersOut] | rw [parents]
  case abiMethods => exact ordinals.keep (by decide) sel satisfied replay rfl
  case output => exact outputStable (by decide) sel satisfied scan rfl rfl rfl
  case lastInput => exact lastInputRunning (ExecutionRows.rowRunning sel satisfied (by decide)).2
  · have run := ExecutionRows.rowRunning sel satisfied (by decide)
    exact run.2.trans (run.1.symm.trans tx)
  · exact (ExecutionRows.transferTarget (by decide) sel satisfied).trans target
  · exact congrArg (fun x : F => (x.val : Int)) phaseOut
  · change word w (CircuitRow.column "COL_CALL_SP_AFTER") = _
    simpa [t, afterCallCoordinator, «starstream::enter_fresh_coordinator», Quint.List.length] using
      (ExecutionRows.pushStack pushing sel satisfied).trans (congrArg (·+1) stack)
  · exact headOut.trans head
  · exact congrArg (fun x : F => (x.val : Int)) depthOut
  · exact (ExecutionRows.arenaStable (by decide) sel satisfied).trans arenaLength
  · exact parentMap
  · exact .cast (EffectDictionary.lengthPreserved satisfied)
      (contextKeepGuest (by decide) (by decide) sel replay ctx rfl (fun h => by cases h))
  · exact saved
  · exact fun h => by rcases h with h | h <;> cases h
  · exact advance.trans (congrArg (·+1) nextCoord)
  · exact (ExecutionRows.nextUtxoStable (by decide) sel satisfied).trans nextUtxo
  · exact fun h => by cases h
  · exact resources.push (by decide) sel satisfied replay running target rfl rfl rfl
  · exact counts.keep (by decide) sel satisfied replay rfl rfl
  · exact stamps.keep (by decide) sel satisfied replay rfl rfl
  · exact tokens.keep (by decide) sel satisfied replay rfl rfl rfl
  · intro _
    refine And.intro ?_ ?slots
    case slots =>
      change (List.range resourceSlots).map (fun i => word w (column "COL_PENDING_RESOURCES_AFTER" i)) =
        ((resourceArguments w).map (forwardedId s)).map (fun id => (id.map coroutineCode).getD 0)
      rw [resourceArguments, List.map_map, List.map_map]
      apply List.map_congr_left
      intro i hi
      exact (forwarded ⟨i, List.mem_range.mp hi⟩).2
    exact pendingCoordinator (by decide) sel satisfied s t rfl

end TraceRefinement.Proof
