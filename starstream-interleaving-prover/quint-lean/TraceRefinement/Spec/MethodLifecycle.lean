import TraceRefinement.Spec.ResourceTypes

open Veil lean_bridge

namespace TraceRefinement

/-- Loading initializes live inputs. An enabled method always belongs to a live UTXO. -/
def MethodLifecycle (s : SpecState) : Prop :=
  ∀ c, c ∈ s.state.enabled_methods →
    c ∈ s.state.utxo_lifecycle ∧
    (s.state.tx_phase = .Loading ∨ Quint.Map.get s.state.enabled_methods c ≠ Quint.Set.ofList [] →
      Quint.Map.get s.state.utxo_lifecycle c = .Live)

theorem MethodLifecycle.callable {s c method} (h : MethodLifecycle s)
    (enabled : method ∈ Quint.Map.get s.state.enabled_methods c) :
    c ∈ s.state.utxo_lifecycle ∧ Quint.Map.get s.state.utxo_lifecycle c = .Live := by
  obtain ⟨member, status⟩ := h c (registeredOfMethod enabled)
  have nonempty : Quint.Map.get s.state.enabled_methods c ≠ Quint.Set.ofList [] := by
    intro eq
    rw [eq] at enabled
    simp [Quint.Set.ofList] at enabled
  exact ⟨member, status (.inr nonempty)⟩

theorem MethodLifecycle.keep {s t : SpecState} (h : MethodLifecycle s)
    (methods : t.state.enabled_methods = s.state.enabled_methods)
    (life : t.state.utxo_lifecycle = s.state.utxo_lifecycle)
    (loading : t.state.tx_phase = .Loading → s.state.tx_phase = .Loading) : MethodLifecycle t := by
  unfold MethodLifecycle
  rw [methods, life]
  intro c mem
  obtain ⟨member, status⟩ := h c mem
  exact ⟨member, fun test => status (test.imp_left loading)⟩

theorem MethodLifecycle.allocate {s t : SpecState} {target : CoroutineId} (h : MethodLifecycle s)
    (methods : t.state.enabled_methods = Quint.Map.put s.state.enabled_methods target (Quint.Set.ofList []))
    (life : t.state.utxo_lifecycle = Quint.Map.put s.state.utxo_lifecycle target .Live)
    (loading : t.state.tx_phase = .Loading → s.state.tx_phase = .Loading) : MethodLifecycle t := by
  unfold MethodLifecycle
  rw [methods, life]
  intro c mem
  by_cases same : c = target
  · subst c; exact ⟨Std.ExtTreeMap.mem_insert_self, fun _ => Quint.Map.get_put_self ..⟩
  · obtain ⟨member, status⟩ := h c ((Quint.Map.mem_put ..).mp mem |>.resolve_left same)
    rw [Quint.Map.get_put_of_ne _ (Ne.symm same), Quint.Map.get_put_of_ne _ (Ne.symm same)]
    exact ⟨putKeeps member, fun test => status (test.imp_left loading)⟩

/-- Preloading extends a live input's ABI. -/
theorem MethodLifecycle.preload {s t : SpecState} {c xs} (h : MethodLifecycle s)
    (loading : s.state.tx_phase = .Loading)
    (present : c ∈ s.state.enabled_methods)
    (methods : t.state.enabled_methods = Quint.Map.put s.state.enabled_methods c xs)
    (life : t.state.utxo_lifecycle = s.state.utxo_lifecycle) : MethodLifecycle t := by
  unfold MethodLifecycle
  rw [methods, life]
  intro k mem
  have known : k ∈ s.state.enabled_methods := ((Quint.Map.mem_put ..).mp mem).elim (fun e => e ▸ present) id
  obtain ⟨member, status⟩ := h k known
  exact ⟨member, fun _ => status (.inl loading)⟩

/-- YieldBegin and RegisterMethod can only change the current UTXO's set. -/
theorem MethodLifecycle.register {s t : SpecState} {xs} (h : MethodLifecycle s)
    (present : s.state.curr ∈ s.state.enabled_methods)
    (methods : t.state.enabled_methods = Quint.Map.put s.state.enabled_methods s.state.curr xs)
    (life : t.state.utxo_lifecycle = s.state.utxo_lifecycle)
    (tx : t.state.tx_phase = s.state.tx_phase)
    (live : Quint.Map.get s.state.utxo_lifecycle s.state.curr = .Live) :
    MethodLifecycle t := by
  unfold MethodLifecycle
  rw [methods, life, tx]
  intro c mem
  by_cases same : c = s.state.curr
  · subst c; exact ⟨(h _ present).1, fun _ => live⟩
  · obtain ⟨member, status⟩ := h c ((Quint.Map.mem_put ..).mp mem |>.resolve_left same)
    rw [Quint.Map.get_put_of_ne _ (Ne.symm same)]
    exact ⟨member, status⟩

theorem MethodLifecycle.finish {s} (h : MethodLifecycle s) (result : List Int)
    (started : s.state.tx_phase ≠ .Loading) (targets : AbiInitialized s) :
    MethodLifecycle (afterReturn s result) := by
  intro c mem
  obtain ⟨member, status⟩ := h c mem
  simp only [afterReturn]
  by_cases same : s.state.curr = c
  · obtain ⟨i, eq, _⟩ := (targets c mem).1
    have utxo : «starstream::is_utxo» s.state.curr = true := by rw [same, eq]; rfl
    rw [ite_eq_left utxo, same]
    refine ⟨Std.ExtTreeMap.mem_insert_self, fun test => ?_⟩
    rw [Quint.Map.get_put_self, ite_eq_right (test.resolve_left started)]
  · split
    · rw [Quint.Map.get_put_of_ne _ same]
      exact ⟨putKeeps member, status⟩
    · exact ⟨member, status⟩

end TraceRefinement
