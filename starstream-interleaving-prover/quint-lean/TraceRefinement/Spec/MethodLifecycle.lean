import TraceRefinement.Spec.ResourceTypes

open Veil lean_bridge

namespace TraceRefinement

/-- Loading initializes live inputs. During execution a nonempty ABI implies liveness
except while the current UTXO builds its ABI. Return commits its lifecycle before
another call can observe those methods. -/
def MethodLifecycle (s : SpecState) : Prop :=
  ∀ c, c ∈ s.state.enabled_methods →
    c ∈ s.state.utxo_lifecycle ∧
    (s.state.tx_phase = .Loading ∨ Quint.Map.get s.state.enabled_methods c ≠ Quint.Set.ofList [] →
      Quint.Map.get s.state.utxo_lifecycle c = .Live ∨
        (s.state.curr = c ∧ s.state.curr_cid_phase = .Registering))

/-- Control cannot leave registration before Return updates the lifecycle. -/
theorem notRegistering {s : SpecState} {op : Opcode} (allowed : Allowed s op)
    (which : op ∈ [Opcode.CallMethod, .CallCoordinator, .NewUtxo, .RaiseEffect, .EnterEffectHandler,
      .ExitEffectHandler, .ResumeEffect, .EnterConstructor, .EnterCall]) :
    s.state.curr_cid_phase ≠ .Registering := by
  intro phase
  simp only [List.mem_cons, List.not_mem_nil, or_false] at which
  rcases which with rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl <;>
    simp [Allowed, action_allowed, FieldRepresentation.get, getFrom, phase] at allowed

theorem MethodLifecycle.callable {s c method} (h : MethodLifecycle s) (allowed : Allowed s .CallMethod)
    (enabled : method ∈ Quint.Map.get s.state.enabled_methods c) :
    c ∈ s.state.utxo_lifecycle ∧ Quint.Map.get s.state.utxo_lifecycle c = .Live := by
  obtain ⟨member, status⟩ := h c (registeredOfMethod enabled)
  have nonempty : Quint.Map.get s.state.enabled_methods c ≠ Quint.Set.ofList [] := by
    intro eq
    rw [eq] at enabled
    simp [Quint.Set.ofList] at enabled
  refine ⟨member, (status (.inr nonempty)).resolve_right ?_⟩
  exact fun p => notRegistering allowed (by simp) p.2

theorem MethodLifecycle.keep {s t : SpecState} (h : MethodLifecycle s)
    (methods : t.state.enabled_methods = s.state.enabled_methods)
    (life : t.state.utxo_lifecycle = s.state.utxo_lifecycle)
    (loading : t.state.tx_phase = .Loading → s.state.tx_phase = .Loading)
    (same : s.state.curr_cid_phase = .Registering →
      t.state.curr = s.state.curr ∧ t.state.curr_cid_phase = .Registering) : MethodLifecycle t := by
  unfold MethodLifecycle
  rw [methods, life]
  intro c mem
  obtain ⟨member, status⟩ := h c mem
  refine ⟨member, fun test => (status (test.imp_left loading)).imp_right ?_⟩
  exact fun ⟨eq, phase⟩ => ⟨(same phase).1.trans eq, (same phase).2⟩

theorem MethodLifecycle.allocate {s t : SpecState} {target : CoroutineId} (h : MethodLifecycle s)
    (methods : t.state.enabled_methods = Quint.Map.put s.state.enabled_methods target (Quint.Set.ofList []))
    (life : t.state.utxo_lifecycle = Quint.Map.put s.state.utxo_lifecycle target .Live)
    (loading : t.state.tx_phase = .Loading → s.state.tx_phase = .Loading)
    (idle : s.state.curr_cid_phase ≠ .Registering) : MethodLifecycle t := by
  unfold MethodLifecycle
  rw [methods, life]
  intro c mem
  by_cases same : c = target
  · subst c; exact ⟨Std.ExtTreeMap.mem_insert_self, fun _ => .inl (Quint.Map.get_put_self ..)⟩
  · obtain ⟨member, status⟩ := h c ((Quint.Map.mem_put ..).mp mem |>.resolve_left same)
    rw [Quint.Map.get_put_of_ne _ (Ne.symm same), Quint.Map.get_put_of_ne _ (Ne.symm same)]
    exact ⟨putKeeps member, fun test => .inl ((status (test.imp_left loading)).resolve_right (fun p => idle p.2))⟩

/-- Preloading extends a live input's ABI. -/
theorem MethodLifecycle.preload {s t : SpecState} {c xs} (h : MethodLifecycle s)
    (loading : s.state.tx_phase = .Loading) (idle : s.state.curr_cid_phase ≠ .Registering)
    (present : c ∈ s.state.enabled_methods)
    (methods : t.state.enabled_methods = Quint.Map.put s.state.enabled_methods c xs)
    (life : t.state.utxo_lifecycle = s.state.utxo_lifecycle) : MethodLifecycle t := by
  unfold MethodLifecycle
  rw [methods, life]
  intro k mem
  have known : k ∈ s.state.enabled_methods := ((Quint.Map.mem_put ..).mp mem).elim (fun e => e ▸ present) id
  obtain ⟨member, status⟩ := h k known
  exact ⟨member, fun _ => .inl ((status (.inl loading)).resolve_right (fun p => idle p.2))⟩

/-- YieldBegin and RegisterMethod can only change the current UTXO's set. -/
theorem MethodLifecycle.register {s t : SpecState} {xs} (h : MethodLifecycle s)
    (present : s.state.curr ∈ s.state.enabled_methods)
    (methods : t.state.enabled_methods = Quint.Map.put s.state.enabled_methods s.state.curr xs)
    (life : t.state.utxo_lifecycle = s.state.utxo_lifecycle)
    (tx : t.state.tx_phase = s.state.tx_phase)
    (curr : t.state.curr = s.state.curr) (phase : t.state.curr_cid_phase = .Registering) :
    MethodLifecycle t := by
  unfold MethodLifecycle
  rw [methods, life, curr, tx]
  intro c mem
  by_cases same : c = s.state.curr
  · subst c; exact ⟨(h _ present).1, fun _ => .inr ⟨rfl, phase⟩⟩
  · obtain ⟨member, status⟩ := h c ((Quint.Map.mem_put ..).mp mem |>.resolve_left same)
    rw [Quint.Map.get_put_of_ne _ (Ne.symm same)]
    exact ⟨member, fun test => .inl ((status test).resolve_right (fun p => same p.1.symm))⟩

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
    refine ⟨Std.ExtTreeMap.mem_insert_self, fun test => .inl ?_⟩
    rw [Quint.Map.get_put_self, ite_eq_right (test.resolve_left started)]
  · split
    · rw [Quint.Map.get_put_of_ne _ same]
      exact ⟨putKeeps member, fun test => .inl ((status test).resolve_right (fun p => same p.1))⟩
    · exact ⟨member, fun test => .inl ((status test).resolve_right (fun p => same p.1))⟩

end TraceRefinement
