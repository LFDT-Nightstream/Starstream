import TraceRefinement.Spec.ResourceSteps

open Starstream
namespace TraceRefinement

theorem memEntrySlot (i : Int) : i ∈ entrySlots ↔ 0 ≤ i ∧ i < (RESOURCE_SLOTS : Int) := by
  simpa [Slots.indices, Slots.length, entrySlots] using Slots.mem_indices i (List.range RESOURCE_SLOTS)

/-- The checked fold in the executable spec installs the same bindings as the ordered
resolver writes. Freshness excludes collisions with both old and earlier new handles. -/
theorem bindSuccess (s : SpecState) (args : ResourceArguments)
    (size : args.length = RESOURCE_SLOTS) (pending : s.pending_resources.length = RESOURCE_SLOTS)
    (tags : ∀ i ∈ entrySlots, (Slots.nth args i).kind = resource_argument_kind (entryId s i))
    (fresh : FreshHandles s.resource_resolver (entryKey s args) (entryId s) entrySlots) :
    bind_resources s args = some (entrySlots.foldl (bindSlot (entryKey s args) (entryId s)) s.resource_resolver) := by
  have order : args.zipIdx = entrySlots.map (fun i => (Slots.nth args i, i.toNat)) := by
    apply List.ext_getElem
    · simp [entrySlots, size]
    · intro i hi hj
      have lt : i < args.length := by simpa using hi
      simp [List.getElem_zipIdx, entrySlots, Slots.nth_eq, lt]
  unfold bind_resources
  rw [order]
  have nd : entrySlots.Nodup := by decide
  have subset : entrySlots ⊆ entrySlots := fun _ h => h
  generalize s.resource_resolver = m at fresh ⊢
  generalize he : entrySlots = slots at nd fresh ⊢
  have aux (slots : List Int) (m : Std.ExtHashMap ResourceKey CoroutineId)
      (sub : slots ⊆ entrySlots) (nd : slots.Nodup)
      (free : FreshHandles m (entryKey s args) (entryId s) slots) :
      (slots.map (fun i => (Slots.nth args i, i.toNat))).foldlM (init := m) (fun bindings (arg, i) => do
        let id ← s.pending_resources[i]?
        guard (arg.kind == resource_argument_kind id)
        match id with
        | none => return bindings
        | some cid =>
          let key : ResourceKey := ⟨s.curr, arg.handle⟩
          guard (key ∉ bindings)
          return bindings.insert key cid) =
        some (slots.foldl (bindSlot (entryKey s args) (entryId s)) m) := by
    induction slots generalizing m with
    | nil => rfl
    | cons i tail ih =>
      obtain ⟨distinct, nd⟩ := List.nodup_cons.mp nd
      have hi := sub List.mem_cons_self
      obtain ⟨lo, lt⟩ := (memEntrySlot i).mp hi
      have hit : s.pending_resources[i.toNat]? = some (entryId s i) := by
        simp [entryId, Slots.nth_eq, show ¬i < 0 by omega,
          List.getElem?_eq_getElem (show i.toNat < s.pending_resources.length by omega)]
      have rest : tail ⊆ entrySlots := fun _ h => sub (List.mem_cons_of_mem _ h)
      have next := ih (m := bindSlot (entryKey s args) (entryId s) m i) rest nd
      have free' : FreshHandles (bindSlot (entryKey s args) (entryId s) m i) (entryKey s args) (entryId s) tail := by
        intro j hj active
        obtain ⟨old, unique⟩ := free j (List.mem_cons_of_mem _ hj) active
        refine ⟨?_, fun k hk => unique k (List.mem_cons_of_mem _ hk)⟩
        unfold bindSlot
        split
        · exact old
        · next eq =>
          intro mem
          have same := (Table.mem_put ..).mp mem |>.resolve_right old
          exact distinct (unique i List.mem_cons_self (by simp [eq]) same.symm ▸ hj)
      rw [List.map_cons, List.foldl_cons, List.foldlM_cons, ← next free']
      have tag := tags i hi
      cases eq : entryId s i with
      | none =>
        rw [eq] at tag hit
        simp [hit, tag, guard, bindSlot, eq]
      | some c =>
        have vacant := (free i List.mem_cons_self (by simp [eq])).1
        rw [eq] at tag hit
        simp [entryKey, handleKey] at vacant
        simp [hit, tag, guard, bindSlot, eq, vacant, entryKey, handleKey]
  exact aux slots m (by rw [← he]) nd fresh

end TraceRefinement
