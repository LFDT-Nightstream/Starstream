import TraceRefinement.Circuit.MethodMembership
import TraceRefinement.Bridge.EffectDictionary
import TraceRefinement.Bridge.Resources
import TraceRefinement.Spec.Invariant

open StarstreamCircuit CircuitRow ExecutionRows Starstream
open ProtogaLattice.Protocols.Memory.MemoryTrace (MemoryState Replay update)
open EffectDictionary (slot length)

namespace TraceRefinement

set_option maxRecDepth 8192

/-- Stamps cannot run ahead of the current generation plus one. This upper bound
keeps stale entries from becoming current after a yield. Cells of future UTXOs
are still unwritten, so allocation needs no RAM writes. -/
def MethodMembership (len : Int) (m : MemoryState) (s : SpecState) : Prop :=
  ∃ name, EffectDictionary.Dictionary name m len ∧
    (∀ i g, m MethodMemory.generation [i] = some g → s.next_utxo_id ≤ i → g = 0) ∧
    (∀ i k v, 0 ≤ k → k < len → m MethodMemory.membership [i,k] = some v → s.next_utxo_id ≤ i → v = 0) ∧
    (∀ i g, m MethodMemory.generation [i] = some g →
      ∀ k, 0 ≤ k → k < len → ∀ v, m MethodMemory.membership [i,k] = some v →
        v ≤ g + 1 ∧
        (CoroutineId.Utxo i ∈ s.enabled_methods →
          (name k ∈ Table.get s.enabled_methods (.Utxo i) ↔ v = g + 1)))

theorem MethodMembership.keep {op w m f s} {t : SpecState} (h : MethodMembership (length w) m s)
    (other : ¬MethodMemory.changesCount op) (sel : Selected op w) (satisfied : circuit.Sat w)
    (replay : Replay m (circuit.events w) f)
    (same : t.enabled_methods = s.enabled_methods)
    (next : t.next_utxo_id = s.next_utxo_id) :
    MethodMembership (word w (column "COL_METHOD_DICTIONARY_LEN_AFTER")) f t := by
  obtain ⟨name, dict, gens, slots, cells⟩ := h
  rw [EffectDictionary.lengthPreserved satisfied]
  refine ⟨name, EffectDictionary.keep replay dict, ?_, ?_, ?_⟩
  · rw [MethodMemory.generationStable (fun e => other (.inl e)) sel replay, next]
    exact gens
  · rw [MethodMemory.membershipStable (fun e => other (.inr e)) sel satisfied replay, next]
    exact slots
  · rw [MethodMemory.generationStable (fun e => other (.inl e)) sel replay,
      MethodMemory.membershipStable (fun e => other (.inr e)) sel satisfied replay, same]
    exact cells

/-- Loading and construction both allocate a fresh UTXO with an empty ABI. -/
theorem MethodMembership.allocateUtxo {op w m f s} {t : SpecState} (h : MethodMembership (length w) m s)
    (other : ¬MethodMemory.changesCount op) (sel : Selected op w) (satisfied : circuit.Sat w)
    (replay : Replay m (circuit.events w) f)
    (next : t.next_utxo_id = s.next_utxo_id + 1)
    (init : t.enabled_methods = Std.ExtHashMap.insert s.enabled_methods (.Utxo s.next_utxo_id) ((∅ : Std.ExtHashSet _))) :
    MethodMembership (word w (column "COL_METHOD_DICTIONARY_LEN_AFTER")) f t := by
  unfold MethodMembership
  rw [next, init]
  obtain ⟨name, dict, gens, slots, cells⟩ := h
  rw [EffectDictionary.lengthPreserved satisfied]
  refine ⟨name, EffectDictionary.keep replay dict, ?_, ?_, ?_⟩
  · rw [MethodMemory.generationStable (fun e => other (.inl e)) sel replay]
    exact fun i g gen p => gens i g gen (Int.le_trans (Int.le_add_one (Int.le_refl _)) p)
  · rw [MethodMemory.membershipStable (fun e => other (.inr e)) sel satisfied replay]
    exact fun i k v lo hi cell p => slots i k v lo hi cell (Int.le_trans (Int.le_add_one (Int.le_refl _)) p)
  · rw [MethodMemory.generationStable (fun e => other (.inl e)) sel replay, MethodMemory.membershipStable (fun e => other (.inr e)) sel satisfied replay]
    intro i g gen k lo hi v cell
    obtain ⟨bound, known⟩ := cells i g gen k lo hi v cell
    refine ⟨bound, ?_⟩
    by_cases same : i = s.next_utxo_id
    · subst i
      have hg := gens _ g gen (Int.le_refl _)
      have hv := slots _ k v lo hi cell (Int.le_refl _)
      simp [hg, hv]
    · simpa [Table.get_put, same, Ne.symm same] using known

theorem MethodMembership.allocate {minting w m f s} (h : MethodMembership (length w) m s)
    (sel : Selected (constructorCall minting) w) (satisfied : circuit.Sat w)
    (replay : Replay m (circuit.events w) f) (ctor args) :
    MethodMembership (word w (column "COL_METHOD_DICTIONARY_LEN_AFTER")) f (afterConstructor s minting ctor args) := by
  cases minting
  · exact h.allocateUtxo (by decide) sel satisfied replay rfl rfl
  · exact h.keep (by decide) sel satisfied replay rfl rfl

/-- Increasing the generation invalidates every slot without clearing individual cells. -/
theorem MethodMembership.reset {w m f s} (h : MethodMembership (length w) m s) (wf : WellFormed s)
    (sel : Selected .yieldBegin w) (satisfied : circuit.Sat w) (replay : Replay m (circuit.events w) f)
    (curr : word w (column "COL_CURR_BEFORE") = coroutineCode s.curr) :
    MethodMembership (word w (column "COL_METHOD_DICTIONARY_LEN_AFTER")) f (afterYieldBegin s) := by
  obtain ⟨name, dict, gens, slots, cells⟩ := h
  obtain ⟨old, read, write⟩ := MethodMemory.advanceGeneration sel satisfied replay
  have utxo : s.curr = .Utxo (word w MethodMemory.index) :=
    coroutineCode_injective (curr.symm.trans (MethodMemory.currentUtxo (by decide) sel satisfied))
  obtain ⟨j, eq, lt⟩ := (wf.targets _ (wf.enabled.curr _ utxo)).1
  rw [utxo] at eq
  cases CoroutineId.Utxo.inj eq
  rw [EffectDictionary.lengthPreserved satisfied]
  refine ⟨name, EffectDictionary.keep replay dict, ?_, ?_, ?_⟩
  · rw [write]
    intro i g gen future
    by_cases same : i = word w MethodMemory.index
    · subst i; exact absurd future (Int.not_le.mpr lt)
    · simp [update, same] at gen; exact gens i g gen future
  · rw [MethodMemory.membershipStable (by decide) sel satisfied replay]
    exact slots
  · rw [write, MethodMemory.membershipStable (by decide) sel satisfied replay]
    intro i g gen k lo hi v cell
    by_cases same : i = word w MethodMemory.index
    · subst i
      simp [update] at gen
      have bound := (cells _ old read k lo hi v cell).1
      refine ⟨by omega, ?_⟩
      simp [afterYieldBegin, utxo, show v ≠ g+1 by omega]
    · simp [update, same] at gen
      simpa [afterYieldBegin, utxo, Table.get_put, same, Ne.symm same] using cells i g gen k lo hi v cell

private theorem memInsert (xs : Std.ExtHashSet EventIdentity) (x y : EventIdentity) : x ∈ Std.ExtHashSet.insert xs y ↔ x ∈ xs ∨ x = y := by
  rw [Std.ExtHashSet.mem_insert, beq_iff_eq, eq_comm, or_comm]

/-- Dictionary uniqueness ensures that adding this method changes no other slot. -/
theorem MethodMembership.append {op w m f s} {t : SpecState} (h : MethodMembership (length w) m s)
    (wf : WellFormed s) (which : MethodMemory.appends op) (sel : Selected op w) (satisfied : circuit.Sat w)
    (replay : Replay m (circuit.events w) f) {target : CoroutineId}
    (utxo : target = .Utxo (word w MethodMemory.index)) (enabled : target ∈ s.enabled_methods)
    (next : t.next_utxo_id = s.next_utxo_id)
    (updated : t.enabled_methods = Table.setBy s.enabled_methods target
      (fun prev => Std.ExtHashSet.insert prev (Operands.eventIdentity w))) :
    MethodMembership (word w (column "COL_METHOD_DICTIONARY_LEN_AFTER")) f t := by
  obtain ⟨name, dict, gens, slots, cells⟩ := h
  have on := MethodMemory.lookup (Or.inl which) sel satisfied
  have decoded := EffectDictionary.nameOfRow replay dict satisfied on
  have valid := EffectDictionary.slotBound satisfied on
  obtain ⟨old, read, write⟩ := MethodMemory.stamp which sel satisfied replay
  change f MethodMemory.membership = update m MethodMemory.membership
    [word w MethodMemory.index, slot w] (old + 1) MethodMemory.membership at write
  obtain ⟨j, eq, lt⟩ := (wf.targets _ enabled).1
  rw [utxo] at eq enabled
  cases CoroutineId.Utxo.inj eq
  rw [EffectDictionary.lengthPreserved satisfied]
  rw [← decoded, utxo] at updated
  unfold MethodMembership
  rw [updated, next]
  refine ⟨name, EffectDictionary.keep replay dict, ?_, ?_, ?_⟩
  · rw [MethodMemory.generationStable (by rcases which with rfl | rfl <;> decide) sel replay]
    exact gens
  · rw [write]
    intro i k v lo hi cell future
    by_cases same : i = word w MethodMemory.index
    · subst i; exact absurd future (Int.not_le.mpr lt)
    · simp [update, same] at cell; exact slots i k v lo hi cell future
  · rw [MethodMemory.generationStable (by rcases which with rfl | rfl <;> decide) sel replay, write]
    intro i g gen k lo hi v cell
    by_cases same : i = word w MethodMemory.index
    · subst i
      have eqg := Option.some.inj (gen.symm.trans read)
      subst g
      by_cases hit : k = slot w
      · subst k
        simp [update] at cell
        simp [Table.setBy, ← cell]
      · simp [update, hit] at cell
        have other : name k ≠ name (slot w) := fun e => hit (dict.unique _ _ lo hi valid.1 valid.2 e)
        obtain ⟨bound, known⟩ := cells _ _ read k lo hi v cell
        refine ⟨bound, ?_⟩
        simpa [Table.setBy, memInsert, other, Ne.symm other] using known enabled
    · simp [update, same] at cell
      simpa [Table.setBy, Table.get_put, same, Ne.symm same] using
        cells i g gen k lo hi v cell

/-- Resolve the caller's handle and compare the current stamp at the selected slot. -/
theorem MethodMembership.query {op w m f s} (which : op = .hasMethod ∨ op = .callMethod) (h : MethodMembership (length w) m s)
    (resolver : Resolver m s.resource_resolver) (wf : WellFormed s)
    (sel : Selected op w) (satisfied : circuit.Sat w) (replay : Replay m (circuit.events w) f)
    (curr : word w (column "COL_CURR_BEFORE") = coroutineCode s.curr) :
    let key := handleKey s (word w ResourceRows.handle)
    let target := Table.get s.resource_resolver key
    key ∈ s.resource_resolver ∧ target = .Utxo (word w MethodMemory.index) ∧
      (Operands.eventIdentity w ∈ Table.get s.enabled_methods target ↔ op = .callMethod ∨ MethodMemory.result w = true) := by
  obtain ⟨name, dict, _, _, cells⟩ := h
  obtain ⟨holder, code⟩ := MethodMemory.resolved which sel satisfied
  have read := ResourceMemory.methodTarget which sel satisfied replay
  rw [holder, curr, code] at read
  let key := handleKey s (word w ResourceRows.handle)
  obtain ⟨bound, value⟩ := resolver key _ read
  have mem := bound.mpr (by omega)
  have target : Table.get s.resource_resolver key = .Utxo (word w MethodMemory.index) :=
    coroutineCode_injective (value mem).symm
  have enabled := (wf.types.bindings key mem).utxo _ target
  rw [target] at enabled
  obtain ⟨g, v, gen, stamp, answer⟩ := MethodMemory.query which sel satisfied replay
  have on := MethodMemory.lookup (Or.inr which) sel satisfied
  have valid := EffectDictionary.slotBound satisfied on
  refine ⟨mem, target, ?_⟩
  rw [target, ← EffectDictionary.nameOfRow replay dict satisfied on, answer]
  exact (cells _ g gen _ valid.1 valid.2 v stamp).2 enabled

end TraceRefinement
