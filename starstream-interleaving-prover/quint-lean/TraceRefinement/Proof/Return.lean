import TraceRefinement.Proof.Resume

/-! A callee returning: the caller gets the turn and finds the result in the frame. -/

open Veil StarstreamCircuit lean_bridge
open ProtogaLattice.Protocols.Memory.MemoryTrace (MemoryState Replay)
open CircuitRow (word)
open PGLApplication (F)

namespace TraceRefinement.Proof

set_option maxRecDepth 8192

private theorem returnAllowed {s : SpecState} (running : s.state.tx_phase = .Running)
    (nonempty : 0 < Quint.List.length s.state.call_stack) (turn : s.state.curr ≠ .Coord 0)
    (phase : s.state.curr_cid_phase = .Executing ∨ s.state.curr_cid_phase = .ConstructorExecuting ∨
      s.state.curr_cid_phase = .Registering) : Allowed s .Return := by
  cases hc : s.state.curr <;> rcases phase with h | h | h <;>
    simp_all [Allowed, action_allowed, FieldRepresentation.get, getFrom]

private theorem bitWord {x : F} (bit : x = 0 ∨ x = 1) : ((x.val : Int) = 1 ↔ x = 1) := by
  rcases bit with h | h <;> rw [h] <;> decide

/-- A return gives the turn back to the frame's caller with the local depth the frame saved, and
leaves the frame for the caller to receive. -/
theorem advanceReturn {events : EventSet} {w m f s} (sel : ExecutionRows.Selected .returnCall w)
    (satisfied : circuit.Sat w) (replay : Replay m (circuit.events w) f)
    (rep : Represents (registers (circuit.stateIn w)) m s) (wf : WellFormed s) (available : RowAvailable events w) :
    ∃ t, MatchingStep events w s t ∧ Represents (registers (circuit.stateOut w)) f t ∧ t.state.tx_signers = s.state.tx_signers := by
  obtain ⟨tx, curr, phase, stack, head, depth, arenaLength, parentMap, ctx, frames, _, nextCoord, nextUtxo, _, resources, counts, stamps, tokens, _, _, scan, ordinals⟩ := rep
  rw [registersIn] at tx curr phase stack head depth arenaLength ctx nextCoord nextUtxo resources stamps tokens
  replace ctx : DispatchContext (EffectDictionary.length w) m s := ctx
  have methods := EffectDictionary.lengthPreserved satisfied
  have running := ExecutionRows.rowRunning sel satisfied (by decide)
  have ht := running.2.trans (running.1.symm.trans tx)
  have txPhase : s.state.tx_phase = .Running := by
    have eq := running.1.symm.trans tx
    revert eq; cases s.state.tx_phase <;> decide
  obtain ⟨phaseIn, balancedRow, plainFrame⟩ := ExecutionRows.returnScope sel satisfied
  have executing : s.state.curr_cid_phase = .Executing ∨ s.state.curr_cid_phase = .ConstructorExecuting ∨
      s.state.curr_cid_phase = .Registering := by
    have bound : phaseCode s.state.curr_cid_phase < 4 := by rw [← phase]; exact phaseIn
    revert bound; cases s.state.curr_cid_phase <;> decide
  have unreturned : ¬Returned s.state.curr_cid_phase := by
    intro r; rcases executing with h | h | h <;> rw [h] at r <;> rcases r with r | r | r <;> cases r
  have nonempty : 0 < Quint.List.length s.state.call_stack := stack ▸ ExecutionRows.rowStackPositive sel satisfied (by decide)
  have len : 0 < s.state.call_stack.length := by simpa [Quint.List.length] using nonempty
  have allowed := returnAllowed txPhase nonempty (runningOfCode curr (ExecutionRows.rowCoroutinePositive sel satisfied (by decide))) executing
  have frameAddr := ExecutionRows.readFrameAddress rfl sel satisfied
  change word w FrameMemory.frame = word w (CircuitRow.column "COL_CALL_SP_BEFORE") - 1 at frameAddr
  change word w (CircuitRow.column "COL_CALL_SP_BEFORE") = (s.state.call_stack.length : Int) at stack
  rw [stack] at frameAddr
  obtain ⟨readCaller, readEffect, readCtor, readDepth⟩ := FrameMemory.returnReads sel satisfied replay
  rw [frameAddr] at readCaller readEffect readCtor readDepth
  have cells := frames.top len
  -- The frame is a program or constructor call, and its flags say which, and who called.
  have plain : («utils::last» s.state.call_stack).kind ≠ .EffectCall := by
    intro effect
    have one := (cells.isEffect _ readEffect).mpr effect
    have zero : word w FrameMemory.isEffect = 0 := congrArg (fun x : F => (x.val : Int)) plainFrame
    rw [zero] at one; cases one
  have kind : («utils::last» s.state.call_stack).kind = .ProgramCall ∨
      («utils::last» s.state.call_stack).kind = .ConstructorCall := by
    cases h : («utils::last» s.state.call_stack).kind <;> simp_all
  have balanced : s.state.effect_local_depth = 0 :=
    depth.symm.trans (congrArg (fun x : F => (x.val : Int)) balancedRow)
  have ctorBit := ExecutionRows.constructorBit satisfied
  have ctorFlag : circuit.env w ExecutionRows.constructorFlag = 1 ↔
      («utils::last» s.state.call_stack).kind = .ConstructorCall :=
    (bitWord ctorBit).symm.trans (cells.constructor _ readCtor)
  have callerCode := cells.caller _ readCaller
  -- Where Quint requires the result the frame expects, the circuit requires the unit result.
  have unit : («utils::last» s.state.call_stack).kind = .ConstructorCall ∨ (∃ i, s.state.curr = .Token i) →
      («utils::last» s.state.call_stack).expected_result = Operands.result w := by
    intro special
    have zeros := ExecutionRows.returnUnit sel satisfied (by
      rcases special with ctor | ⟨i, token⟩
      · exact Or.inr (ctorFlag.mpr ctor)
      · exact Or.inl ⟨i, by rw [token] at curr; exact curr⟩)
    rw [wf.anchored.units unreturned _ (lastFrame_mem len)]
    symm
    exact (List.map_congr_left (g := fun _ => (0 : Int)) fun i hi => by
      rw [zeros ⟨i, List.mem_range.mp hi⟩]; rfl).trans (by decide)
  have parents := BoundaryReplay.parentUnwritten sel (by decide) replay
  have outcome := ExecutionRows.returnPhase sel satisfied
  have stable := FrameMemory.stable (by decide) sel satisfied replay
  obtain ⟨name, dict, tables, _⟩ := ctx
  refine ⟨afterReturn s (Operands.result w), matchingStepOfBranch .returnCall sel.active rfl
    (returnStep s _ allowed (Operands.validResult w) kind balanced unit (available _ sel.active)), ?_, rfl⟩
  constructor <;> try first | rw [registersOut] | rw [parents]
  case abiMethods => exact ordinals.keep (by decide) sel satisfied replay rfl
  case output => exact outputStable (by decide) sel satisfied scan rfl rfl rfl
  case lastInput => exact lastInputRunning running.2
  · exact ht
  · exact (ExecutionRows.transferTarget (by decide) sel satisfied).trans callerCode
  · change word w (CircuitRow.column "COL_CURR_PHASE_AFTER") = phaseCode (afterReturn s _).state.curr_cid_phase
    by_cases ctor : («utils::last» s.state.call_stack).kind = .ConstructorCall
    · simp only [afterReturn, ctor, ↓reduceIte]
      exact (outcome.2 (ctorFlag.mpr ctor)).trans (by decide)
    · simp only [afterReturn, ctor, ↓reduceIte]
      exact (outcome.1 (ctorBit.resolve_right fun on => ctor (ctorFlag.mp on))).trans (by decide)
  · change word w (CircuitRow.column "COL_CALL_SP_AFTER") = Quint.List.length (afterReturn s _).state.call_stack
    rw [stackAfterReturn, ExecutionRows.stackStable (by decide) sel satisfied, stack]
    simp [Quint.List.length]
  · exact (ExecutionRows.returnContext sel satisfied).1.trans head
  · exact (ExecutionRows.returnContext sel satisfied).2.trans (cells.savedDepth _ readDepth)
  · exact (ExecutionRows.arenaStable (by decide) sel satisfied).trans arenaLength
  · exact parentMap
  · refine .cast methods ⟨name, EffectDictionary.keep replay dict, tablesKeep (by decide) (by decide) sel replay tables,
      fun searching => ?_⟩
    revert searching
    simp only [afterReturn]
    split_ifs <;> intro h <;> cases h
  · rw [stackAfterReturn]; exact (frames.keep stable).result _
  · intro _
    rw [lastAfterReturn s _ len]
    exact resultHandedOver (Or.inr rfl) sel satisfied
  · exact (ExecutionRows.nextCoordStable (by decide) sel satisfied).trans nextCoord
  · exact (ExecutionRows.nextUtxoStable (by decide) sel satisfied).trans nextUtxo
  · intro h
    revert h
    simp only [afterReturn]
    split_ifs <;> intro h <;> cases h
  · exact resources.keep (by decide) sel satisfied replay rfl rfl rfl
  · exact counts.keep (by decide) sel satisfied replay rfl rfl
  · exact stamps.keep (by decide) sel satisfied replay rfl rfl
  · exact tokens.keep (by decide) sel satisfied replay rfl rfl rfl
  · exact by simp only [afterReturn]; split_ifs <;> intro h <;> cases h

end TraceRefinement.Proof
