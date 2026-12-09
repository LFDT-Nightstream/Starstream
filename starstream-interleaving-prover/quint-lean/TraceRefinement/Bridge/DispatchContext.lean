import TraceRefinement.Bridge.EffectFrame
import TraceRefinement.Circuit.EffectMemory
import TraceRefinement.Bridge.ScopeTables

open StarstreamCircuit CircuitRow lean_bridge NightstreamFPrime.Spec.Nebula.MemoryTrace ExecutionRows

namespace TraceRefinement

/-- Only a pending search can inspect the top effect frame in this opcode set. -/
def Pending (name : Int → String) (m : MemoryState) (s : SpecState) : Prop :=
  s.state.curr_cid_phase = .EffectHandlerPending →
    (∀ i, s.state.curr ≠ .Token i) ∧
    ∃ slot limbs, EffectFrame.Stored m (Quint.List.length s.state.call_stack - 1) slot limbs ∧
      («utils::last» s.state.call_stack).kind = .EffectCall ∧
      («utils::last» s.state.call_stack).expected_identity = some (name slot) ∧
      («utils::last» s.state.call_stack).expected_arguments = EffectOperands.decodeArguments limbs

/-- The dictionary, scope tables and pending frame for a dictionary of `len` slots. -/
def DispatchContext (owner : CoroutineId → Int) (len : Int) (m : MemoryState) (s : SpecState) : Prop :=
  ∃ name, EffectDictionary.Dictionary name m len ∧ ScopeTables owner name len m s.state.effect_arena ∧ Pending name m s

theorem DispatchContext.cast {owner a b m s} (same : a = b) (ctx : DispatchContext owner b m s) :
    DispatchContext owner a m s := same ▸ ctx

theorem tablesKeep {owner name len m f arena op w}
    (notPush : op ≠ .pushEffectHandlerFrame) (notAdd : op ≠ .addEffectHandler)
    (sel : Selected op w) (replay : Replay m (circuit.events w) f)
    (tables : ScopeTables owner name len m arena) : ScopeTables owner name len f arena :=
  tables.keep (EffectMemory.metadataStable notPush sel replay).1 (EffectMemory.metadataStable notPush sel replay).2
    (EffectMemory.registrationsStable notAdd sel replay)

theorem contextKeepGuest {owner m f s t op w}
    (notPush : op ≠ .pushEffectHandlerFrame) (notAdd : op ≠ .addEffectHandler)
    (sel : Selected op w) (replay : Replay m (circuit.events w) f)
    (ctx : DispatchContext owner (EffectDictionary.length w) m s) (same : t.state.effect_arena = s.state.effect_arena)
    (guest : t.state.curr_cid_phase ≠ .EffectHandlerPending) : DispatchContext owner (EffectDictionary.length w) f t := by
  obtain ⟨name, d, tables, _⟩ := ctx
  exact ⟨name, EffectDictionary.keep replay d, same ▸ tablesKeep notPush notAdd sel replay tables, fun h => (guest h).elim⟩

theorem contextPush {owner m f s w} (sel : Selected .pushEffectHandlerFrame w) (replay : Replay m (circuit.events w) f)
    (ctx : DispatchContext owner (EffectDictionary.length w) m s) (guest : s.state.curr_cid_phase ≠ .EffectHandlerPending)
    (fresh : word w (column "COL_EFFECT_ARENA_LEN_AFTER") = Quint.List.length s.state.effect_arena + 1)
    (current : word w (column "COL_CURR_BEFORE") = owner s.state.curr) :
    DispatchContext owner (EffectDictionary.length w) f (afterPush s (EffectOperands.frameId w)) := by
  obtain ⟨name, d, tables, _⟩ := ctx
  refine ⟨name, EffectDictionary.keep replay d, tables.allocate _ ?_ ?_
    (EffectMemory.registrationsStable (by decide) sel replay), fun h => (guest h).elim⟩
  · intro a
    have h := EffectMemory.pushWrites sel replay (1 : Fin 3) a
    change f ScopeMemory.owner a = (if a = [word w (column "COL_EFFECT_ARENA_LEN_AFTER")] then some (word w (column "COL_CURR_BEFORE")) else m ScopeMemory.owner a) at h
    rwa [fresh, current] at h
  · intro a
    have h := EffectMemory.pushWrites sel replay (2 : Fin 3) a
    change f ScopeMemory.frameId a = (if a = [word w (column "COL_EFFECT_ARENA_LEN_AFTER")] then some (EffectOperands.frameId w) else m ScopeMemory.frameId a) at h
    rwa [fresh] at h

theorem contextAdd {owner m f s w} (sel : Selected .addEffectHandler w) (satisfied : circuit.Sat w)
    (replay : Replay m (circuit.events w) f) (ctx : DispatchContext owner (EffectDictionary.length w) m s)
    (guest : s.state.curr_cid_phase ≠ .EffectHandlerPending) (i : Nat) (bounds : i < s.state.effect_arena.length)
    (head : word w (column "COL_EFFECT_HEAD_BEFORE") = (i : Int)+1) :
    DispatchContext owner (EffectDictionary.length w) f (afterAdd s i (EffectOperands.effect w)) := by
  obtain ⟨name, d, tables, _⟩ := ctx
  have on := lookupOn (Or.inl rfl) sel satisfied
  have key := EffectDictionary.nameOfRow replay d satisfied on
  rw [← key]
  obtain ⟨owners,ids⟩ := EffectMemory.metadataStable (by decide) sel replay
  refine ⟨name, EffectDictionary.keep replay d, tables.register i _ bounds
    (EffectDictionary.slotBound satisfied on) d.unique owners ids ?_, fun h => (guest h).elim⟩
  intro a
  have h := EffectMemory.addWrites sel satisfied replay a
  change f ScopeMemory.registered a = (if a = [word w (column "COL_EFFECT_HEAD_BEFORE"), EffectDictionary.slot w] then some 1 else m ScopeMemory.registered a) at h
  rwa [head] at h

theorem contextRaise {owner m f s w} (sel : Selected .raiseEffect w) (satisfied : circuit.Sat w)
    (replay : Replay m (circuit.events w) f) (ctx : DispatchContext owner (EffectDictionary.length w) m s)
    (nonToken : ∀ i, s.state.curr ≠ .Token i)
    (stack : word w (column "COL_CALL_SP_BEFORE") = Quint.List.length s.state.call_stack) :
    DispatchContext owner (EffectDictionary.length w) f (afterRaise s (EffectOperands.effect w) (EffectOperands.arguments w)) := by
  obtain ⟨name, d, tables, _⟩ := ctx
  refine ⟨name, EffectDictionary.keep replay d, tablesKeep (by decide) (by decide) sel replay tables, fun _ =>
    ⟨nonToken, EffectDictionary.slot w, fun i => word w (EffectOperands.limb i), ?_, ?_, ?_, ?_⟩⟩
  · have stored := EffectFrame.raiseStores sel satisfied replay
    rw [show word w EffectFrame.frame = _ from (writeFrameAddress sel satisfied).trans stack] at stored
    simpa [afterRaise, Quint.List.length, EffectFrame.idx, EffectDictionary.slot] using stored
  all_goals
    simp [afterRaise, «utils::last», Quint.List.nth, Quint.List.length, List.getD_eq_getElem?_getD,
      EffectDictionary.nameOfRow replay d satisfied (lookupOn (Or.inr (Or.inl rfl)) sel satisfied),
      show ¬(s.state.call_stack.length : Int) < 0 by omega, EffectOperands.argumentsFromLimbs satisfied]

end TraceRefinement
