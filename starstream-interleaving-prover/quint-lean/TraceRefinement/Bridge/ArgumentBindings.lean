import TraceRefinement.Bridge.Resources
import TraceRefinement.Spec.EnterCall

open lean_bridge hiding Event
open ProtogaLattice.Protocols.Memory.MemoryTrace

namespace TraceRefinement

def bindingWrite (key : Int → ResourceKey) (ids : Int → Option CoroutineId) (i : Int) : List Event :=
  match ids i with
  | none => []
  | some c => [.write ResourceMemory.resolver (resolverAddress (key i)) (coroutineCode c) (some 0)]

/-- Each checked write requires an unbound handle. Replaying the rest against the
extended map also rules out duplicate handles among the active slots. -/
theorem Resolver.bindArguments {m f bindings} (r : Resolver m bindings)
    (key : Int → ResourceKey) (ids : Int → Option CoroutineId) (slots : List Int)
    (live : ∀ i ∈ slots, ∀ c, ids i = some c → coroutineCode c ≠ 0)
    (run : Replay m (slots.flatMap (bindingWrite key ids)) f) :
    FreshHandles bindings key ids slots ∧ Resolver f (slots.foldl (bindSlot key ids) bindings) := by
  induction slots generalizing m bindings with
  | nil =>
    cases run
    exact ⟨(by intro _ h; cases h), r⟩
  | cons i slots ih =>
    have rest := fun j (h : j ∈ slots) => live j (List.mem_cons_of_mem _ h)
    rw [List.flatMap_cons] at run
    rw [List.foldl_cons]
    cases supplied : ids i with
    | none =>
      simp only [bindingWrite, supplied, List.nil_append] at run
      obtain ⟨fresh, out⟩ := ih r rest run
      refine ⟨?_, by simpa only [bindSlot, supplied] using out⟩
      intro j hj used
      rcases List.mem_cons.mp hj with rfl | hj
      · exact (used supplied).elim
      obtain ⟨free, unique⟩ := fresh j hj used
      refine ⟨free, ?_⟩
      intro k hk active
      rcases List.mem_cons.mp hk with rfl | hk
      · exact (active supplied).elim
      exact unique k hk active
    | some c =>
      simp only [bindingWrite, supplied, List.cons_append, List.nil_append] at run
      cases run with
      | cons step tail =>
        cases step with
        | write check =>
          have free : key i ∉ bindings := fun member =>
            (r _ 0 check).1.mp member rfl
          have next := r.bind (key := key i) (target := c)
            (f := update m ResourceMemory.resolver (resolverAddress (key i)) (coroutineCode c))
            (live i List.mem_cons_self c supplied) rfl
          obtain ⟨fresh, out⟩ := ih next rest tail
          refine ⟨?_, by simpa only [bindSlot, supplied] using out⟩
          intro j hj used
          rcases List.mem_cons.mp hj with rfl | hj
          · refine ⟨free, ?_⟩
            intro k hk active same
            rcases List.mem_cons.mp hk with h | hk
            · exact h
            exact ((fresh k hk active).1 ((Quint.Map.mem_put ..).mpr (Or.inl same))).elim
          obtain ⟨unbound, unique⟩ := fresh j hj used
          refine ⟨fun member => unbound ((Quint.Map.mem_put ..).mpr (Or.inr member)), ?_⟩
          intro k hk active same
          rcases List.mem_cons.mp hk with rfl | hk
          · exact (unbound ((Quint.Map.mem_put ..).mpr (Or.inl same.symm))).elim
          exact unique k hk active same

end TraceRefinement
