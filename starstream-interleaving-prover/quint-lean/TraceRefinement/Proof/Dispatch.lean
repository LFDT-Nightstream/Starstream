import TraceRefinement.Proof.Basic
import TraceRefinement.Circuit.EffectMemory
import TraceRefinement.Circuit.FrameMemory

/-! Effect dispatch: raising an effect, skipping a candidate scope and entering the matching one. -/

open Veil StarstreamCircuit lean_bridge
open ProtogaLattice.Protocols.Memory.MemoryTrace (MemoryState Replay)
open CircuitRow (word)
open SignerROM (assertSignedBySelector requestedSigner)
open SignerBridge (Preloaded signerMember)
open PGLApplication (F)
open PopEffectHandlerFrame (popEffectHandlerFrameSelector effectDepthBefore effectDepthAfter)

namespace TraceRefinement.Proof

set_option maxRecDepth 8192

/-- Raising pushes the pending effect frame that skip and enter then consume. -/
theorem advanceRaise {events : EventSet} {w m f s} (sel : ExecutionRows.Selected .raiseEffect w)
    (satisfied : circuit.Sat w) (replay : Replay m (circuit.events w) f)
    (rep : Represents (registers (circuit.stateIn w)) m s) (available : RowAvailable events w) :
    ∃ t, MatchingStep events w s t ∧ Represents (registers (circuit.stateOut w)) f t ∧ t.state.tx_signers = s.state.tx_signers := by
  obtain ⟨tx, curr, phase, stack, head, depth, arenaLength, parentMap, ctx, frames, _, nextCoord, nextUtxo, _, resources, counts, stamps, tokens, _, _, scan, ordinals⟩ := rep
  rw [registersIn] at tx curr phase stack head depth arenaLength ctx nextCoord nextUtxo resources stamps tokens
  replace ctx : DispatchContext (EffectDictionary.length w) m s := ctx
  have methods := EffectDictionary.lengthPreserved satisfied
  have running := ExecutionRows.rowRunning sel satisfied (by decide)
  have txPhase : s.state.tx_phase = .Running := by
    have eq := running.1.symm.trans tx
    revert eq
    cases s.state.tx_phase <;> decide
  have nonempty : 0 < Quint.List.length s.state.call_stack := stack ▸ ExecutionRows.rowStackPositive sel satisfied (by decide)
  have live : s.state.curr_cid_phase = .Executing ∨ s.state.curr_cid_phase = .ConstructorExecuting ∨
      s.state.curr_cid_phase = .EffectHandlerExecuting := by
    have vals := ExecutionRows.raisePhase sel satisfied
    change word w (CircuitRow.column "COL_CURR_PHASE_BEFORE") = _ at phase
    change word w (CircuitRow.column "COL_CURR_PHASE_BEFORE") = 0 ∨ word w (CircuitRow.column "COL_CURR_PHASE_BEFORE") = 1 ∨ word w (CircuitRow.column "COL_CURR_PHASE_BEFORE") = 4 ∨ word w (CircuitRow.column "COL_CURR_PHASE_BEFORE") = 5 at vals
    simp only [phase] at vals
    revert vals
    cases s.state.curr_cid_phase <;> decide
  have nonToken (i : Int) (hc : s.state.curr = .Token i) : False := by
    rw [hc] at curr
    exact ExecutionRows.eventOwnerNotToken (Or.inr (Or.inl rfl)) sel satisfied i curr
  have turn := runningOfCode curr (ExecutionRows.rowCoroutinePositive sel satisfied (by decide))
  have allowed : Allowed s .RaiseEffect := by
    rcases live with h | h | h <;> cases hc : s.state.curr <;>
      simp_all [Allowed, action_allowed, FieldRepresentation.get, getFrom]
  let t := afterRaise s (Operands.eventIdentity w) (Operands.arguments w)
  refine ⟨t, matchingStepOfBranch .raiseEffect sel.active rfl
      (raiseStep _ _ _ allowed (Operands.validArguments w) (available _ sel.active)), ?_, rfl⟩
  have stable := ExecutionRows.raiseHeadDepth sel satisfied
  have parents := BoundaryReplay.parentUnwritten sel (by decide) replay
  constructor <;> try first | rw [registersOut] | rw [parents]
  case abiMethods => exact ordinals.keep (by decide) sel satisfied replay rfl
  case output => exact outputStable (by decide) sel satisfied scan rfl rfl rfl
  case lastInput => exact lastInputRunning running.2
  · exact running.2.trans (running.1.symm.trans tx)
  · exact (ExecutionRows.transferTarget (by decide) sel satisfied).trans ((ExecutionRows.raiseFrame sel satisfied).2.2.trans curr)
  · exact congrArg (fun x : F => (x.val : Int)) (ExecutionRows.raiseFrame sel satisfied).2.1
  · change word w (CircuitRow.column "COL_CALL_SP_AFTER") = _
    simpa [t, afterRaise, Quint.List.length] using (ExecutionRows.pushStack rfl sel satisfied).trans (congrArg (·+1) stack)
  · exact stable.1.trans head
  · exact stable.2.trans depth
  · exact (ExecutionRows.arenaStable (by decide) sel satisfied).trans arenaLength
  · exact parentMap
  · exact .cast methods (contextRaise sel satisfied replay ctx nonToken stack)
  · have saves := ExecutionRows.pushSaves rfl sel satisfied
    have address : word w FrameMemory.frame = (s.state.call_stack.length : Int) :=
      (ExecutionRows.writeFrameAddress rfl sel satisfied).trans stack
    have writes := FrameMemory.pushWrites rfl sel satisfied replay
    rw [address] at writes
    have plain : word w FrameMemory.constructor = 0 :=
      congrArg (fun x : F => (x.val : Int)) (ExecutionRows.raisePlain sel satisfied)
    refine frames.push _ writes ⟨curr, ?_, ⟨fun on => (by rw [plain] at on; cases on), fun ctor => (by cases ctor)⟩,
      saves.1.trans phase, saves.2.1.trans head, saves.2.2.trans depth⟩
    have flag : word w FrameMemory.isEffect = 1 :=
      congrArg (fun x : F => (x.val : Int)) (ExecutionRows.effectFrame (Or.inl rfl) sel satisfied)
    exact ⟨fun _ => rfl, fun _ => flag⟩
  · exact fun h => by rcases h with h | h <;> cases h
  · exact (ExecutionRows.nextCoordStable (by decide) sel satisfied).trans nextCoord
  · exact (ExecutionRows.nextUtxoStable (by decide) sel satisfied).trans nextUtxo
  · exact fun h => by cases h
  · exact resources.keep (by decide) sel satisfied replay rfl rfl rfl
  · exact counts.keep (by decide) sel satisfied replay rfl rfl
  · exact stamps.keep (by decide) sel satisfied replay rfl rfl
  · exact tokens.keep (by decide) sel satisfied replay rfl rfl rfl
  · exact fun h => by cases h

theorem advanceSearch {events : EventSet} {op w m f s}
    (which : op = .skipEffectHandler ∨ op = .enterEffectHandler) (sel : ExecutionRows.Selected op w)
    (satisfied : circuit.Sat w) (replay : Replay m (circuit.events w) f) (rep : Represents (registers (circuit.stateIn w)) m s) (wf : WellFormed s) (available : RowAvailable events w) :
    ∃ t, MatchingStep events w s t ∧ Represents (registers (circuit.stateOut w)) f t ∧ t.state.tx_signers = s.state.tx_signers := by
  obtain ⟨tx, curr, phase, stack, head, depth, arenaLength, parentMap, ctx, frames, _, nextCoord, nextUtxo, _, resources, counts, stamps, tokens, _, _, scan, ordinals⟩ := rep
  rw [registersIn] at tx curr phase stack head depth arenaLength ctx nextCoord nextUtxo resources stamps tokens
  replace ctx : DispatchContext (EffectDictionary.length w) m s := ctx
  have methods := EffectDictionary.lengthPreserved satisfied
  have exec : op.isExecution = true := by rcases which with rfl | rfl <;> decide
  have running := ExecutionRows.rowRunning sel satisfied exec
  have ht := running.2.trans (running.1.symm.trans tx)
  have txPhase : s.state.tx_phase = .Running := by
    have eq := running.1.symm.trans tx
    revert eq; cases s.state.tx_phase <;> decide
  have stackPos := ExecutionRows.rowStackPositive sel satisfied exec
  have nonempty : 0 < Quint.List.length s.state.call_stack := stack ▸ stackPos
  have pending : s.state.curr_cid_phase = .EffectHandlerPending := by
    have fourteen : circuit.env w (CircuitRow.column "COL_CURR_PHASE_BEFORE") = 14 := by
      rcases which with rfl | rfl
      · exact (ExecutionRows.skipScope sel satisfied).2.2.1
      · exact (ExecutionRows.enterScope sel satisfied).2.2.1
    have eq := (congrArg (fun x : F => (x.val : Int)) fourteen).symm.trans phase
    revert eq; cases s.state.curr_cid_phase <;> decide
  have framesOut : CallFrames f s.state.call_stack :=
    frames.keep (FrameMemory.stable (by rcases which with rfl | rfl <;> decide) sel satisfied replay)
  have turn := runningOfCode curr (ExecutionRows.rowCoroutinePositive sel satisfied exec)
  obtain ⟨name, dict, tables, pre⟩ := ctx
  obtain ⟨nonToken, slot, limbs, stored, kind, identity, arguments⟩ := pre pending
  have hs := (ExecutionRows.stackStable (by rcases which with rfl | rfl <;> decide) sel satisfied).trans stack
  have coordStable := (ExecutionRows.nextCoordStable (by rcases which with rfl | rfl <;> decide) sel satisfied).trans nextCoord
  have hn := (ExecutionRows.nextUtxoStable (by rcases which with rfl | rfl <;> decide) sel satisfied).trans nextUtxo
  have parents := BoundaryReplay.parentUnwritten sel (by rcases which with rfl | rfl <;> decide) replay
  have arena := (ExecutionRows.arenaStable (by rcases which with rfl | rfl <;> decide) sel satisfied).trans arenaLength
  have tablesOut := tablesKeep (by rcases which with rfl | rfl <;> decide)
    (by rcases which with rfl | rfl <;> decide) sel replay tables
  have dictOut := EffectDictionary.keep replay dict
  have frameAddr := ExecutionRows.readFrameAddress (by rcases which with rfl | rfl <;> rfl) sel satisfied
  change word w EffectFrame.frame = word w (CircuitRow.column "COL_CALL_SP_BEFORE") - 1 at frameAddr
  change word w (CircuitRow.column "COL_CALL_SP_BEFORE") = _ at stack
  rw [stack] at frameAddr
  have indexRead := EffectFrame.readIndex which sel replay
  rw [frameAddr, stored.1] at indexRead
  have indexEq : slot = EffectDictionary.slot w := Option.some.inj indexRead
  subst slot
  have lookup := ExecutionRows.lookupOn (Or.inr (Or.inr (Or.symm which))) sel satisfied
  have slotIn := EffectDictionary.slotBound satisfied lookup
  have nameEq := EffectDictionary.nameOfRow replay dict satisfied lookup
  rw [nameEq] at identity
  obtain ⟨readParent, readReg⟩ := EffectMemory.searchReads which sel satisfied replay
  change m ScopeMemory.parent [word w (CircuitRow.column "COL_EFFECT_HEAD_BEFORE")] = _ at readParent
  change m ScopeMemory.registered [word w (CircuitRow.column "COL_EFFECT_HEAD_BEFORE"),EffectDictionary.slot w] = _ at readReg
  change word w (CircuitRow.column "COL_EFFECT_HEAD_BEFORE") = _ at head
  -- The circuit's inverse witness, not the contents of memory, excludes an exhausted search.
  have candidate := ExecutionRows.searchHeadPositive which sel satisfied
  change 0 < word w (CircuitRow.column "COL_EFFECT_HEAD_BEFORE") at candidate
  rw [head] at readParent readReg candidate
  cases visible : s.state.effect_head with
  | none => simp [visible, headCode] at candidate
  | some i =>
    rw [visible] at readParent readReg
    obtain ⟨lo, bound⟩ := wf.links.visible i visible
    let j := i.toNat
    have ji : (j : Int) = i := Int.toNat_of_nonneg lo
    have small : j < s.state.effect_arena.length := by omega
    let node := s.state.effect_arena[j]
    have atNode : s.state.effect_arena[j]? = some node := List.getElem?_eq_getElem small
    have nth : Quint.List.nth s.state.effect_arena i = node := by
      simp only [Quint.List.nth, show ¬i < 0 by omega, ↓reduceIte, List.getD_eq_getElem?_getD]
      change s.state.effect_arena[j]?.getD default = node
      rw [atNode]; rfl
    have parent : word w (CircuitRow.column "COL_EFFECT_HEAD_AFTER") =
        headCode (Quint.List.nth s.state.effect_arena i).parent := by
      rw [nth]; exact parentMap j node atNode _ (by simpa [ji, headCode] using readParent)
    have member := tables.registration j (EffectDictionary.slot w) _ slotIn.1 slotIn.2
      (by simpa [ji, headCode] using readReg)
    simp only [registeredAt, atNode, Option.some.injEq, exists_eq_left', nameEq] at member
    rcases which with rfl | rfl
    · have allowed : Allowed s .SkipEffectHandler := by
        cases hc : s.state.curr <;> simp_all [Allowed, action_allowed, FieldRepresentation.get, getFrom]
      have absent : Operands.eventIdentity w ∉ node.effects := by simpa using member.symm
      refine ⟨afterSkip s i, matchingStepOfBranch .skipEffectHandler sel.active rfl
        (skipStep s i _ allowed kind identity visible (nth ▸ absent) (available _ sel.active)),
        ?_, rfl⟩
      constructor <;> try first | rw [registersOut] | rw [parents]
      case abiMethods => exact ordinals.keep (by decide) sel satisfied replay rfl
      case output => exact outputStable (by decide) sel satisfied scan rfl rfl rfl
      case lastInput => exact lastInputRunning running.2
      · exact ht
      · exact (ExecutionRows.rowCurrPreserved (by decide) sel satisfied).trans curr
      · rw [show (afterSkip s i).state.curr_cid_phase = .EffectHandlerPending from pending]
        exact congrArg (fun x : F => (x.val : Int)) (ExecutionRows.skipScope sel satisfied).2.2.2
      · exact hs
      · exact parent
      · exact (ExecutionRows.skipDepth sel satisfied).trans depth
      · exact arena
      · exact parentMap
      · exact .cast methods ⟨name, dictOut, tablesOut, fun _ => ⟨nonToken, EffectDictionary.slot w, limbs,
          EffectFrame.keep (by decide) sel replay stored, kind, nameEq ▸ identity, arguments⟩⟩
      · exact framesOut
      · exact fun h => by rcases h with h | h <;> exact absurd (pending.symm.trans h) (by decide)
      · exact coordStable
      · exact hn
      · exact fun h => absurd (pending.symm.trans h) (by decide)
      · exact resources.keep (by decide) sel satisfied replay rfl rfl rfl
      · exact counts.keep (by decide) sel satisfied replay rfl rfl
      · exact stamps.keep (by decide) sel satisfied replay rfl rfl
      · exact tokens.keep (by decide) sel satisfied replay rfl rfl rfl
      · exact fun h => absurd (pending.symm.trans h) (by decide)
    · have allowed : Allowed s .EnterEffectHandler := by
        cases hc : s.state.curr <;> simp_all [Allowed, action_allowed, FieldRepresentation.get, getFrom]
      have present : Operands.eventIdentity w ∈ node.effects := member.mp (by decide)
      obtain ⟨ownerRead, frameRead⟩ := EffectMemory.enterReads sel replay
      change m ScopeMemory.owner [word w (CircuitRow.column "COL_EFFECT_HEAD_BEFORE")] = _ at ownerRead
      change m ScopeMemory.frameId [word w (CircuitRow.column "COL_EFFECT_HEAD_BEFORE")] = _ at frameRead
      obtain ⟨owners, ids⟩ := tables.metadata j node atNode
      have owner := owners _ (by simpa [ji, head, visible, headCode] using ownerRead)
      have frame := ids _ (by simpa [ji, head, visible, headCode] using frameRead)
      have argLimb (n : Fin 8) : limbs n = word w (Operands.argumentLimb n) := by
        have read := EffectFrame.readArgs sel satisfied replay n
        rw [frameAddr, stored.2] at read
        exact Option.some.inj read
      have args : («utils::last» s.state.call_stack).expected_arguments = Operands.arguments w := by
        rw [arguments, Operands.argumentsFromLimbs satisfied]
        unfold Operands.decodeArguments
        apply List.map_congr_left
        intro n hn
        have bound := List.mem_range.mp hn
        rw [argLimb ⟨2*n, by omega⟩, argLimb ⟨2*n+1, by omega⟩]
      let id := Operands.effectFrameId w
      let t := afterEnter s i id (Operands.eventIdentity w) (Operands.arguments w)
      refine ⟨t, matchingStepOfBranch .enterEffectHandler sel.active rfl
        (enterStep s i id _ _ allowed (Operands.validArguments w) kind identity args visible
          (nth ▸ present) (nth ▸ frame.symm) (available _ sel.active)), ?_, rfl⟩
      constructor <;> try first | rw [registersOut] | rw [parents]
      case abiMethods => exact ordinals.keep (by decide) sel satisfied replay rfl
      case output => exact outputStable (by decide) sel satisfied scan rfl rfl rfl
      case lastInput => exact lastInputRunning running.2
      · exact ht
      · change word w (CircuitRow.column "COL_CURR_AFTER") = coroutineCode (Quint.List.nth s.state.effect_arena i).owner
        rw [nth]; exact (ExecutionRows.transferTarget (by decide) sel satisfied).trans owner
      · exact congrArg (fun x : F => (x.val : Int)) (ExecutionRows.enterScope sel satisfied).2.2.2.1
      · exact hs
      · exact parent
      · exact congrArg (fun x : F => (x.val : Int)) (ExecutionRows.enterScope sel satisfied).2.2.2.2
      · exact arena
      · exact parentMap
      · exact .cast methods ⟨name, dictOut, tablesOut, fun h => by cases h⟩
      · exact framesOut
      · exact fun h => by rcases h with h | h <;> cases h
      · exact coordStable
      · exact hn
      · exact fun h => by cases h
      · exact resources.keep (by decide) sel satisfied replay rfl rfl rfl
      · exact counts.keep (by decide) sel satisfied replay rfl rfl
      · exact stamps.keep (by decide) sel satisfied replay rfl rfl
      · exact tokens.keep (by decide) sel satisfied replay rfl rfl rfl
      · exact fun h => by cases h

end TraceRefinement.Proof
