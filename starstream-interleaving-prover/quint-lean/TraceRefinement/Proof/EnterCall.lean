import TraceRefinement.Proof.Basic
import TraceRefinement.Proof.ResourceArguments
import TraceRefinement.Circuit.ArgumentWrites
import TraceRefinement.Bridge.ArgumentBindings

open Veil StarstreamCircuit lean_bridge CircuitRow
open ProtogaLattice.Protocols.Memory.MemoryTrace (Replay)
open PGLApplication (F)
open ResourceRows (resourceSlots)

namespace TraceRefinement.Proof

set_option maxRecDepth 8192

private theorem slotIndex {i : Int} (hi : i ∈ entrySlots) : ∃ j : Fin resourceSlots, i = (j.val : Int) := by
  rw [entrySlots, Quint.List.mem_range, ← resourceSlotsEq] at hi
  exact ⟨⟨i.toNat, by omega⟩, by simp; omega⟩

private theorem liveId {s} (wf : WellFormed s) (i : Int) (c : CoroutineId)
    (hit : entryId s i = some c) : coroutineCode c ≠ 0 := by
  have mem : some c ∈ s.state.pending_resources := by
    unfold entryId at hit
    rw [Quint.List.nth_eq] at hit
    split at hit
    · contradiction
    cases h : s.state.pending_resources[i.toNat]? with
    | none => rw [h] at hit; contradiction
    | some v => rw [h] at hit; exact hit ▸ List.mem_of_getElem? h
  intro zero
  exact (wf.types.arguments c mem).2 0 (coroutineCode_injective (b := .Coord 0) zero)

/-- Each slot has a corresponding pending ID, including the empty slots. -/
private theorem pendingId {w} {s : SpecState}
    (slots : (rowRegisters w "_BEFORE").pendingResources =
      s.state.pending_resources.map (fun id => (id.map coroutineCode).getD 0)) (i : Fin resourceSlots) :
    word w (column "COL_PENDING_RESOURCES_BEFORE" i) =
      ((entryId s i.val).map coroutineCode).getD 0 := by
  have hit : (s.state.pending_resources[i.val]?).map (fun id => (id.map coroutineCode).getD 0) =
      some (word w (column "COL_PENDING_RESOURCES_BEFORE" i)) := by
    rw [← List.getElem?_map, ← slots]
    fin_cases i <;> rfl
  unfold entryId
  rw [Quint.List.nth_eq, ite_eq_right (by omega), Int.toNat_natCast]
  cases h : s.state.pending_resources[i.val]? <;> rw [h] at hit
  · contradiction
  · exact (Option.some.inj hit).symm

private theorem slotAgreement {w} {s : SpecState} (sel : ExecutionRows.Selected .enterCall w)
    (satisfied : circuit.Sat w) (wf : WellFormed s)
    (curr : word w (column "COL_CURR_BEFORE") = coroutineCode s.state.curr)
    (slots : (rowRegisters w "_BEFORE").pendingResources =
      s.state.pending_resources.map (fun id => (id.map coroutineCode).getD 0)) (i : Fin resourceSlots) :
    (Quint.List.nth (resourceArguments w) i.val).kind = «starstream::resource_argument_kind» (entryId s i.val) ∧
    ResourceMemory.slotWrite w i = bindingWrite (entryKey s (resourceArguments w)) (entryId s) i.val := by
  obtain ⟨transfer, shape⟩ := CoordinatorRows.entrySlot sel satisfied i
  have code := transfer.trans (pendingId slots i)
  rw [argumentAt]
  change CoordinatorRows.kind w i = _ ∧ _
  rcases shape with ⟨zero, unused, off⟩ | ⟨kind, on, q, packed⟩
  · have empty : entryId s i.val = none := by
      cases h : entryId s i.val with
      | none => rfl
      | some c =>
        rw [h] at code
        exact absurd (code.symm.trans unused) (liveId wf _ c h)
    rw [empty, zero, ResourceMemory.slotWrite, off, bindingWrite, empty]
    simp
    rfl
  · cases h : entryId s i.val with
    | none =>
      rw [h] at code
      change word w (ResourceRows.resourceId i) = 0 at code
      omega
    | some c =>
      rw [h] at code
      change word w (ResourceRows.resourceId i) = coroutineCode c at code
      constructor
      · rw [code] at packed
        cases c <;> simp only [coroutineCode, Encoding.packCoroutine, Encoding.CoroutineKind.Coord,
          Encoding.CoroutineKind.Utxo, Encoding.CoroutineKind.Token] at packed
        · omega
        · change _ = 1; omega
        · change _ = 2; omega
      · rw [ResourceMemory.slotWrite, on, ite_eq_left rfl, curr, code, bindingWrite, h, entryKey, argumentAt]
        rfl

/-- Enter a method or coordinator, consuming its pending operands and binding fresh handles. -/
theorem advanceEnterCall {events : EventSet} {w m f s}
    (sel : ExecutionRows.Selected .enterCall w)
    (satisfied : circuit.Sat w) (replay : Replay m (circuit.events w) f)
    (rep : Represents (registers (circuit.stateIn w)) m s) (wf : WellFormed s) (available : RowAvailable events w) :
    ∃ t, MatchingStep events w s t ∧ Represents (registers (circuit.stateOut w)) f t ∧
      t.state.tx_signers = s.state.tx_signers := by
  obtain ⟨tx, curr, phase, stack, head, depth, arenaLength, parentMap, ctx, frames, _, nextCoord, nextUtxo, _, resources, counts, stamps,
    tokens, call, _, scan, ordinals⟩ := rep
  rw [registersIn] at tx curr phase stack head depth arenaLength ctx nextCoord nextUtxo resources stamps tokens call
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
  have notToken (i : Int) (eq : s.state.curr = .Token i) : False := by
    rw [eq] at curr
    exact ExecutionRows.eventOwnerNotToken (by decide) sel satisfied i curr
  have turn := runningOfCode curr (ExecutionRows.rowCoroutinePositive sel satisfied (by decide))
  have nonempty : 0 < Quint.List.length s.state.call_stack := stack ▸ ExecutionRows.rowStackPositive sel satisfied (by decide)
  have allowed : Allowed s .EnterCall := by
    simp [Allowed, action_allowed, FieldRepresentation.get, getFrom, turn, entering, txPhase, nonempty]
  have kind : («utils::last» s.state.call_stack).kind = .ProgramCall := by
    have len : 0 < s.state.call_stack.length := by simpa [Quint.List.length] using nonempty
    have addr : word w FrameMemory.frame = (s.state.call_stack.length : Int) - 1 :=
      (ExecutionRows.readFrameAddress rfl sel satisfied).trans (congrArg (· - 1) stack)
    obtain ⟨effect, ctor⟩ := FrameMemory.enterCallReads sel satisfied replay
    rw [addr] at effect ctor
    obtain ⟨noEffect, noCtor⟩ := ExecutionRows.enterCallFrame sel satisfied
    have plain := (frames.top len).isEffect _ effect
    have regular := (frames.top len).constructor _ ctor
    have e : word w FrameMemory.isEffect = 0 := congrArg (fun x : F => (x.val : Int)) noEffect
    have c : word w FrameMemory.constructor = 0 := congrArg (fun x : F => (x.val : Int)) noCtor
    rw [e] at plain
    rw [c] at regular
    cases h : («utils::last» s.state.call_stack).kind <;>
      first | rfl | exact absurd (plain.mpr h) (by decide) | exact absurd (regular.mpr h) (by decide)
  have pending : PendingCall (rowRegisters w "_BEFORE") s ∧
      (rowRegisters w "_BEFORE").pendingResources =
        s.state.pending_resources.map (fun id => (id.map coroutineCode).getD 0) := by
    have handoff := call entering
    cases eq : s.state.curr <;> rw [eq] at handoff <;> first | exact handoff | exact (notToken _ eq).elim
  obtain ⟨⟨expectedArgs, expectedIdentity⟩, slots⟩ := pending
  obtain ⟨args, identity⟩ := ExecutionRows.entryHandoff (by decide) sel satisfied
  have arguments := expectedArgs.trans (pendingArguments "_BEFORE" args).symm
  have name := expectedIdentity.trans (congrArg some (pendingIdentity "_BEFORE" identity).symm)
  have agree := slotAgreement sel satisfied wf curr slots
  obtain ⟨stop, run, final⟩ := ResourceMemory.entryWrites sel satisfied replay
  have writes : ResourceMemory.slotWrite w =
      fun i : Fin resourceSlots => bindingWrite (entryKey s (resourceArguments w)) (entryId s) i.val :=
    funext fun i => (agree i).2
  rw [writes] at run
  obtain ⟨fresh, out⟩ := resources.resolver.bindArguments (entryKey s (resourceArguments w)) (entryId s)
    entrySlots (fun i _ => liveId wf i) (f := stop) run
  let t := afterEnterCall s (Operands.eventIdentity w) (Operands.arguments w) (resourceArguments w)
  have bindings : Resolver f t.state.resource_resolver := by
    unfold Resolver
    rw [← final]
    exact out
  refine ⟨t, matchingStepOfBranch .enterCall sel.active rfl
    (enterCallStep s _ _ _ allowed (Operands.validArguments w) (validResources (Or.inr rfl) sel satisfied)
      kind arguments name ?_ ?_ fresh (available _ sel.active)), ?_, rfl⟩
  · intro i hi
    obtain ⟨j, rfl⟩ := indexOfArgument hi
    fin_cases j <;> decide
  · intro i hi
    obtain ⟨j, rfl⟩ := slotIndex hi
    exact (agree j).1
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
  · exact resources.keepInstances (by decide) sel satisfied replay rfl rfl bindings
  · exact counts.keep (by decide) sel satisfied replay rfl rfl
  · exact stamps.keep (by decide) sel satisfied replay rfl rfl
  · exact tokens.keep (by decide) sel satisfied replay rfl rfl rfl
  · exact fun h => by cases h

end TraceRefinement.Proof
