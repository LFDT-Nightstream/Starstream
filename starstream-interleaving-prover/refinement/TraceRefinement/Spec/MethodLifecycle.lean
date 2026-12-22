import TraceRefinement.Spec.ResourceTypes

open Starstream

namespace TraceRefinement

/-- Loading initializes live inputs. An enabled method always belongs to a live UTXO. -/
def MethodLifecycle (s : SpecState) : Prop :=
  ∀ c, c ∈ s.enabled_methods →
    c ∈ s.utxo_lifecycle ∧
    (s.tx_phase = .Loading ∨ Table.get s.enabled_methods c ≠ (∅ : Std.ExtHashSet _) →
      Table.get s.utxo_lifecycle c = .Live)

theorem MethodLifecycle.callable {s c method} (h : MethodLifecycle s)
    (enabled : method ∈ Table.get s.enabled_methods c) :
    c ∈ s.utxo_lifecycle ∧ Table.get s.utxo_lifecycle c = .Live := by
  obtain ⟨member, status⟩ := h c (registeredOfMethod enabled)
  have nonempty : Table.get s.enabled_methods c ≠ (∅ : Std.ExtHashSet _) := by
    intro eq
    rw [eq] at enabled
    simp at enabled
  exact ⟨member, status (.inr nonempty)⟩

theorem MethodLifecycle.keep {s t : SpecState} (h : MethodLifecycle s)
    (methods : t.enabled_methods = s.enabled_methods)
    (life : t.utxo_lifecycle = s.utxo_lifecycle)
    (loading : t.tx_phase = .Loading → s.tx_phase = .Loading) : MethodLifecycle t := by
  unfold MethodLifecycle
  rw [methods, life]
  intro c mem
  obtain ⟨member, status⟩ := h c mem
  exact ⟨member, fun test => status (test.imp_left loading)⟩

theorem MethodLifecycle.allocate {s t : SpecState} {target : CoroutineId} (h : MethodLifecycle s)
    (methods : t.enabled_methods = Std.ExtHashMap.insert s.enabled_methods target ((∅ : Std.ExtHashSet _)))
    (life : t.utxo_lifecycle = Std.ExtHashMap.insert s.utxo_lifecycle target .Live)
    (loading : t.tx_phase = .Loading → s.tx_phase = .Loading) : MethodLifecycle t := by
  unfold MethodLifecycle
  rw [methods, life]
  intro c mem
  by_cases same : c = target
  · subst c; exact ⟨Std.ExtHashMap.mem_insert_self, fun _ => Table.get_put_self ..⟩
  · obtain ⟨member, status⟩ := h c ((Table.mem_put ..).mp mem |>.resolve_left same)
    rw [Table.get_put_of_ne _ (Ne.symm same), Table.get_put_of_ne _ (Ne.symm same)]
    exact ⟨putKeeps member, fun test => status (test.imp_left loading)⟩

/-- Preloading extends a live input's ABI. -/
theorem MethodLifecycle.preload {s t : SpecState} {c xs} (h : MethodLifecycle s)
    (loading : s.tx_phase = .Loading)
    (present : c ∈ s.enabled_methods)
    (methods : t.enabled_methods = Std.ExtHashMap.insert s.enabled_methods c xs)
    (life : t.utxo_lifecycle = s.utxo_lifecycle) : MethodLifecycle t := by
  unfold MethodLifecycle
  rw [methods, life]
  intro k mem
  have known : k ∈ s.enabled_methods := ((Table.mem_put ..).mp mem).elim (fun e => e ▸ present) id
  obtain ⟨member, status⟩ := h k known
  exact ⟨member, fun _ => status (.inl loading)⟩

/-- YieldBegin and RegisterMethod can only change the current UTXO's set. -/
theorem MethodLifecycle.register {s t : SpecState} {xs} (h : MethodLifecycle s)
    (present : s.curr ∈ s.enabled_methods)
    (methods : t.enabled_methods = Std.ExtHashMap.insert s.enabled_methods s.curr xs)
    (life : t.utxo_lifecycle = s.utxo_lifecycle)
    (tx : t.tx_phase = s.tx_phase)
    (live : Table.get s.utxo_lifecycle s.curr = .Live) :
    MethodLifecycle t := by
  unfold MethodLifecycle
  rw [methods, life, tx]
  intro c mem
  by_cases same : c = s.curr
  · subst c; exact ⟨(h _ present).1, fun _ => live⟩
  · obtain ⟨member, status⟩ := h c ((Table.mem_put ..).mp mem |>.resolve_left same)
    rw [Table.get_put_of_ne _ (Ne.symm same)]
    exact ⟨member, status⟩

theorem MethodLifecycle.finish {s} (h : MethodLifecycle s) (result : List Int)
    (started : s.tx_phase ≠ .Loading) (targets : AbiInitialized s) :
    MethodLifecycle (afterReturn s result) := by
  intro c mem
  obtain ⟨member, status⟩ := h c mem
  simp only [afterReturn]
  by_cases same : s.curr = c
  · obtain ⟨i, eq, _⟩ := (targets c mem).1
    have utxo : is_utxo s.curr = true := by rw [same, eq]; rfl
    rw [ite_eq_left utxo, same]
    refine ⟨Std.ExtHashMap.mem_insert_self, fun test => ?_⟩
    rw [Table.get_put_self, ite_eq_right (test.resolve_left started)]
  · split
    · rw [Table.get_put_of_ne _ same]
      exact ⟨putKeeps member, status⟩
    · exact ⟨member, status⟩

end TraceRefinement
