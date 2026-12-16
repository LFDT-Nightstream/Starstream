import TraceRefinement.Spec.CallStack

/-! How token type information travels from loading and minting to attachment. -/

open Veil lean_bridge

namespace TraceRefinement

abbrev TokenTypeTable := Quint.Map CoroutineId Int

/-- A token used as a resource has already received its component-local type ID. -/
def TypedResource (types : TokenTypeTable) (c : CoroutineId) : Prop :=
  ∀ i, c = .Token i → c ∈ types

/-- Every bound handle that resolves to a token resolves to a typed one. -/
def TypedBindings (types : TokenTypeTable) (bindings : Quint.Map ResourceKey CoroutineId) : Prop :=
  ∀ key, key ∈ bindings → TypedResource types (Quint.Map.get bindings key)

def TypedArguments (types : TokenTypeTable) (args : List (Option CoroutineId)) : Prop :=
  ∀ c, some c ∈ args → TypedResource types c

/-- During loading the allocator counts initialized inputs. Later, tokens flow through
the argument slots, resolver and instance stack. Mint pushes its instance one step
before EnterMint initializes it, so only that token may still be untyped. -/
structure TokenTypes (s : SpecState) : Prop where
  inputs : s.state.tx_phase = .Loading → ∀ i, 0 ≤ i → i < s.state.next_token_id →
    CoroutineId.Token i ∈ s.state.token_type_ids
  bindings : TypedBindings s.state.token_type_ids s.state.resource_resolver
  arguments : TypedArguments s.state.token_type_ids s.state.pending_resources
  instances : ∀ c ∈ s.state.instance_stack, TypedResource s.state.token_type_ids c ∨
    (s.state.curr_cid_phase = .CtorEnterPending ∧ c = s.state.curr)

theorem TypedBindings.put {types bindings key c} (h : TypedBindings types bindings)
    (typed : TypedResource types c) : TypedBindings types (Quint.Map.put bindings key c) := by
  intro k mem
  by_cases same : k = key
  · subst k; simpa using typed
  · rw [Quint.Map.get_put_of_ne _ (Ne.symm same)]
    exact h k ((Quint.Map.mem_put ..).mp mem |>.resolve_left same)

theorem TokenTypes.ready {s} (h : TokenTypes s) (entered : s.state.curr_cid_phase ≠ .CtorEnterPending) :
    ∀ c ∈ s.state.instance_stack, TypedResource s.state.token_type_ids c :=
  fun c mem => (h.instances c mem).resolve_right fun pending => entered pending.1

theorem TokenTypes.load {s : SpecState} (h : TokenTypes s) (id : Int) (loading : s.state.tx_phase = .Loading)
    (i : Int) (lo : 0 ≤ i) (hi : i < s.state.next_token_id + 1) :
    CoroutineId.Token i ∈ Quint.Map.put s.state.token_type_ids (.Token s.state.next_token_id) id := by
  by_cases same : i = s.state.next_token_id
  · subst i; exact Std.ExtTreeMap.mem_insert_self
  · exact putKeeps (h.inputs loading i lo (by omega))

/-- Loading an input or entering a mint extends the type table. -/
theorem TokenTypes.initType {s t : SpecState} (h : TokenTypes s) {c : CoroutineId} {id : Int}
    (types : t.state.token_type_ids = Quint.Map.put s.state.token_type_ids c id)
    (inputs : t.state.tx_phase = .Loading → ∀ i, 0 ≤ i → i < t.state.next_token_id → CoroutineId.Token i ∈ t.state.token_type_ids)
    (pending : s.state.curr_cid_phase = .CtorEnterPending → c = s.state.curr)
    (resolver : t.state.resource_resolver = s.state.resource_resolver)
    (args : t.state.pending_resources = s.state.pending_resources)
    (stack : t.state.instance_stack = s.state.instance_stack) : TokenTypes t := by
  refine ⟨inputs, ?_, ?_, ?_⟩
  · rw [types, resolver]
    exact fun k mem i eq => putKeeps (h.bindings k mem i eq)
  · rw [types, args]
    exact fun x mem i eq => putKeeps (h.arguments x mem i eq)
  · intro x mem
    left; rw [types]
    rcases h.instances x (stack ▸ mem) with typed | ⟨phase, eq⟩
    · exact fun i token => putKeeps (typed i token)
    · rw [eq, ← pending phase]
      exact fun _ _ => Std.ExtTreeMap.mem_insert_self

private theorem appendMap {α β : Type} (xs : List α) (f : α → β) (acc : List β) :
    Quint.List.foldl xs acc (fun ys x => ys ++ [f x]) = acc ++ xs.map f := by
  unfold Quint.List.foldl
  induction xs generalizing acc with
  | nil => simp
  | cons x xs ih => simp [ih]

/-- Only valid packed words decode to token IDs, so the index is nonnegative. -/
private theorem decodedToken {word i : Int} (eq : «starstream::decode_entry_resource» word = some (.Token i)) :
    0 ≤ i := by
  unfold «starstream::decode_entry_resource» at eq
  simp only [«starstream::is_u32», Bool.not_eq_true', decide_eq_true_eq] at eq
  split_ifs at eq
  all_goals simp_all [«starstream::ID_TAG_STRIDE», Quint.Int.div]
  rw [← eq]
  exact Int.tdiv_nonneg (by omega) (by decide)

theorem TokenTypes.beginExecution {s} (h : TokenTypes s) (loading : s.state.tx_phase = .Loading)
    (ids : List Int)
    (loaded : ∀ i ∈ Quint.List.indices ids,
      (match Quint.List.nth (Quint.List.foldl ids [] fun slots word =>
          slots ++ [«starstream::decode_entry_resource» word]) i with
       | some resource => is_loaded_input (χ := FieldAbstractType ∅) resource (Theory.mk (events := ∅)) s
       | none => decide (Quint.List.nth ids i = «starstream::EMPTY_ENTRY_SLOT»)) = true) :
    TypedArguments s.state.token_type_ids (Quint.List.foldl ids [] fun slots word =>
      slots ++ [«starstream::decode_entry_resource» word]) := by
  rw [appendMap, List.nil_append] at loaded ⊢
  rintro c mem j rfl
  obtain ⟨i, hit⟩ := List.getElem?_of_mem mem
  have lt : i < ids.length := by
    by_contra! bad
    rw [List.getElem?_eq_none (by simpa using bad)] at hit
    contradiction
  have guard := loaded i ((Quint.List.mem_indices ..).mpr ⟨by omega, by simpa [Quint.List.length]⟩)
  rw [Quint.List.nth_eq, ite_eq_right (by omega), Int.toNat_natCast, hit] at guard
  obtain ⟨word, _, eq⟩ := List.mem_map.mp mem
  exact h.inputs loading j (decodedToken eq) (of_decide_eq_true guard)

/-- Coordinator calls forward only values already held by the caller. -/
theorem TypedBindings.forward {types bindings} (h : TypedBindings types bindings)
    {α : Type} (args : List α) (kind : α → Int) (key : α → ResourceKey)
    (bound : ∀ arg ∈ args, kind arg ≠ 0 → key arg ∈ bindings) :
    TypedArguments types (Quint.List.foldl args [] fun acc arg =>
      acc ++ [if kind arg = 0 then none else some (Quint.Map.get bindings (key arg))]) := by
  rw [appendMap, List.nil_append]
  intro c mem
  obtain ⟨arg, present, eq⟩ := List.mem_map.mp mem
  split at eq
  · contradiction
  · next forwarded => exact Option.some.inj eq ▸ h (key arg) (bound arg present forwarded)

/-- EnterCall binds the incoming resource arguments in the callee's namespace. -/
theorem TypedBindings.enter {types bindings args} (h : TypedBindings types bindings)
    (typed : TypedArguments types args) (indices : List Int) (key : Int → ResourceKey) :
    TypedBindings types (Quint.List.foldl indices bindings fun acc i =>
      match Quint.List.nth args i with
      | none => acc
      | some c => Quint.Map.put acc (key i) c) := by
  unfold Quint.List.foldl
  induction indices generalizing bindings with
  | nil => exact h
  | cons i tail ih =>
    rw [List.foldl_cons]
    apply ih
    cases eq : Quint.List.nth args i with
    | none => exact h
    | some c =>
      apply h.put
      apply typed
      rw [Quint.List.nth_eq] at eq
      split at eq
      · contradiction
      · cases hit : args[i.toNat]? with
        | none => rw [hit] at eq; contradiction
        | some v => rw [hit] at eq; exact eq ▸ List.mem_of_getElem? hit

theorem TypedResource.ofUtxo {types c} (utxo : «starstream::is_utxo» c = true) : TypedResource types c := by
  rintro _ rfl; cases utxo

theorem TokenTypes.top {s} (h : TokenTypes s) (entered : s.state.curr_cid_phase ≠ .CtorEnterPending) :
    TypedResource s.state.token_type_ids («utils::last» s.state.instance_stack) := by
  by_cases len : 0 < s.state.instance_stack.length
  · apply h.ready entered
    apply Quint.List.nth_mem
    · unfold Quint.List.length; omega
    · omega
  · have empty : s.state.instance_stack = [] := List.eq_nil_of_length_eq_zero (by omega)
    rw [empty]
    exact fun _ eq => nomatch eq

theorem TokenTypes.push {s t : SpecState} (h : TokenTypes s) {target : CoroutineId}
    (entered : s.state.curr_cid_phase ≠ .CtorEnterPending) (started : t.state.tx_phase ≠ .Loading)
    (types : t.state.token_type_ids = s.state.token_type_ids)
    (resolver : t.state.resource_resolver = s.state.resource_resolver)
    (args : TypedArguments s.state.token_type_ids t.state.pending_resources)
    (stack : t.state.instance_stack = s.state.instance_stack ++ [target])
    (new : TypedResource s.state.token_type_ids target ∨
      (t.state.curr_cid_phase = .CtorEnterPending ∧ target = t.state.curr)) : TokenTypes t := by
  refine ⟨fun l => (started l).elim, by rw [types, resolver]; exact h.bindings, types ▸ args, ?_⟩
  rw [types, stack]
  intro c mem
  rcases List.mem_append.mp mem with old | last
  · exact Or.inl (h.ready entered c old)
  · exact List.mem_singleton.mp last ▸ new

/-- Steps that leave the stack alone after constructor entry cannot expose an untyped token. -/
theorem TokenTypes.move {s t : SpecState} (h : TokenTypes s)
    (entered : s.state.curr_cid_phase ≠ .CtorEnterPending ∨ «starstream::is_utxo» s.state.curr = true)
    (started : t.state.tx_phase ≠ .Loading)
    (types : t.state.token_type_ids = s.state.token_type_ids)
    (resolver : TypedBindings s.state.token_type_ids t.state.resource_resolver)
    (args : TypedArguments s.state.token_type_ids t.state.pending_resources)
    (stack : t.state.instance_stack = s.state.instance_stack) : TokenTypes t := by
  refine ⟨fun l => (started l).elim, types ▸ resolver, types ▸ args, ?_⟩
  rw [types, stack]
  intro c mem
  left
  rcases h.instances c mem with typed | ⟨phase, eq⟩
  · exact typed
  · rw [eq]; exact .ofUtxo (entered.resolve_left fun ne => ne phase)

end TraceRefinement
