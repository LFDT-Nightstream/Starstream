import TraceRefinement.Spec.CallStack

/-! Domain invariants for resources passed through handles, arguments and instances. -/

open Veil lean_bridge

namespace TraceRefinement

abbrev TokenTypeTable := Quint.Map CoroutineId Int

abbrev MethodTable := Quint.Map CoroutineId (Quint.Set String)

/-- A bound token has a type ID and a bound UTXO has an enabled-method set, possibly empty. -/
structure TypedResource (types : TokenTypeTable) (methods : MethodTable) (c : CoroutineId) : Prop where
  token : ∀ i, c = .Token i → c ∈ types
  utxo : Registered methods c

def TypedBindings (types : TokenTypeTable) (methods : MethodTable) (bindings : Quint.Map ResourceKey CoroutineId) : Prop :=
  ∀ key, key ∈ bindings → TypedResource types methods (Quint.Map.get bindings key)

/-- Pending arguments can only be UTXOs or tokens. The resolver itself need not
exclude coordinators for this property to hold. -/
def TypedArguments (types : TokenTypeTable) (methods : MethodTable) (args : List (Option CoroutineId)) : Prop :=
  ∀ c, some c ∈ args → TypedResource types methods c ∧ ∀ i, c ≠ .Coord i

/-- Mint pushes its instance before EnterMint initializes it. Only that token can lack a type. -/
structure ResourceTypes (s : SpecState) : Prop where
  allocated : ∀ i, 0 ≤ i → i < s.state.next_token_id →
    CoroutineId.Token i ∈ s.state.token_type_ids ∨
      (s.state.curr_cid_phase = .CtorEnterPending ∧ s.state.curr = .Token i)
  bindings : TypedBindings s.state.token_type_ids s.state.enabled_methods s.state.resource_resolver
  arguments : TypedArguments s.state.token_type_ids s.state.enabled_methods s.state.pending_resources
  instances : ∀ c ∈ s.state.instance_stack, TypedResource s.state.token_type_ids s.state.enabled_methods c ∨
    (s.state.curr_cid_phase = .CtorEnterPending ∧ c = s.state.curr ∧ ∃ i, c = .Token i)

theorem TypedResource.extend {types methods more c} (h : TypedResource types methods c)
    (keep : ∀ k, k ∈ methods → k ∈ more) : TypedResource types more c :=
  ⟨h.token, fun i eq => keep _ (h.utxo i eq)⟩

theorem TypedResource.coord {types methods i} : TypedResource types methods (.Coord i) :=
  ⟨(fun _ h => nomatch h), fun _ h => nomatch h⟩

theorem TypedBindings.put {types methods bindings key c} (h : TypedBindings types methods bindings)
    (typed : TypedResource types methods c) : TypedBindings types methods (Quint.Map.put bindings key c) := by
  intro k mem
  by_cases same : k = key
  · subst k; simpa using typed
  · rw [Quint.Map.get_put_of_ne _ (Ne.symm same)]
    exact h k ((Quint.Map.mem_put ..).mp mem |>.resolve_left same)

theorem ResourceTypes.ready {s} (h : ResourceTypes s) (entered : s.state.curr_cid_phase ≠ .CtorEnterPending) :
    ∀ c ∈ s.state.instance_stack, TypedResource s.state.token_type_ids s.state.enabled_methods c :=
  fun c mem => (h.instances c mem).resolve_right fun pending => entered pending.1

theorem ResourceTypes.typed {s} (h : ResourceTypes s)
    (entered : s.state.curr_cid_phase ≠ .CtorEnterPending) (i : Int) (lo : 0 ≤ i) (hi : i < s.state.next_token_id) :
    CoroutineId.Token i ∈ s.state.token_type_ids :=
  (h.allocated i lo hi).resolve_right fun pending => entered pending.1

theorem ResourceTypes.finishMint {s} (h : ResourceTypes s) (id : Int)
    (i : Int) (lo : 0 ≤ i) (hi : i < s.state.next_token_id) :
    CoroutineId.Token i ∈ Quint.Map.put s.state.token_type_ids s.state.curr id := by
  rcases h.allocated i lo hi with mem | ⟨_, eq⟩
  · exact putKeeps mem
  · rw [eq]; exact Std.ExtTreeMap.mem_insert_self

theorem ResourceTypes.load {s : SpecState} (h : ResourceTypes s) (id : Int) (entered : s.state.curr_cid_phase ≠ .CtorEnterPending)
    (i : Int) (lo : 0 ≤ i) (hi : i < s.state.next_token_id + 1) :
    CoroutineId.Token i ∈ Quint.Map.put s.state.token_type_ids (.Token s.state.next_token_id) id := by
  by_cases same : i = s.state.next_token_id
  · subst i; exact Std.ExtTreeMap.mem_insert_self
  · exact putKeeps (h.typed entered i lo (by omega))

/-- Loading an input or entering a mint extends the type table. -/
theorem ResourceTypes.initType {s t : SpecState} (h : ResourceTypes s) {c : CoroutineId} {id : Int}
    (types : t.state.token_type_ids = Quint.Map.put s.state.token_type_ids c id)
    (allocated : ∀ i, 0 ≤ i → i < t.state.next_token_id → CoroutineId.Token i ∈ t.state.token_type_ids)
    (pending : s.state.curr_cid_phase = .CtorEnterPending → c = s.state.curr)
    (resolver : t.state.resource_resolver = s.state.resource_resolver)
    (args : t.state.pending_resources = s.state.pending_resources)
    (stack : t.state.instance_stack = s.state.instance_stack)
    (methods : t.state.enabled_methods = s.state.enabled_methods) : ResourceTypes t := by
  refine ⟨fun i lo hi => .inl (allocated i lo hi), ?_, ?_, ?_⟩
  · rw [types, resolver, methods]
    exact fun k mem => ⟨fun i eq => putKeeps ((h.bindings k mem).token i eq), (h.bindings k mem).utxo⟩
  · rw [types, args, methods]
    exact fun x mem => ⟨⟨fun i eq => putKeeps ((h.arguments x mem).1.token i eq), (h.arguments x mem).1.utxo⟩,
      (h.arguments x mem).2⟩
  · intro x mem
    left; rw [types, methods]
    rcases h.instances x (stack ▸ mem) with typed | ⟨phase, eq, i, token⟩
    · exact ⟨fun i e => putKeeps (typed.token i e), typed.utxo⟩
    · exact ⟨fun _ _ => by rw [pending phase, ← eq]; exact Std.ExtTreeMap.mem_insert_self,
        fun j e => by cases token.symm.trans e⟩

/-- Loading a UTXO or preloading a method extends the method table. -/
theorem ResourceTypes.loadMethods {s t : SpecState} (h : ResourceTypes s)
    (phase : t.state.curr_cid_phase = s.state.curr_cid_phase) (curr : t.state.curr = s.state.curr)
    (types : t.state.token_type_ids = s.state.token_type_ids)
    (tokens : t.state.next_token_id = s.state.next_token_id)
    (resolver : t.state.resource_resolver = s.state.resource_resolver)
    (args : t.state.pending_resources = s.state.pending_resources)
    (stack : t.state.instance_stack = s.state.instance_stack)
    (more : ∀ k, k ∈ s.state.enabled_methods → k ∈ t.state.enabled_methods) : ResourceTypes t := by
  refine ⟨by rw [types, tokens, phase, curr]; exact h.allocated, ?_, ?_, ?_⟩
  · rw [types, resolver]; exact fun k mem => (h.bindings k mem).extend more
  · rw [types, args]; exact fun x mem => ⟨(h.arguments x mem).1.extend more, (h.arguments x mem).2⟩
  · rw [types, stack, phase, curr]; exact fun x mem => (h.instances x mem).imp (·.extend more) id

/-- Both coordinator actions build pending resources by appending one decoded ID per slot. -/
theorem appendMap {α β : Type} (xs : List α) (f : α → β) (acc : List β) :
    Quint.List.foldl xs acc (fun ys x => ys ++ [f x]) = acc ++ xs.map f := by
  unfold Quint.List.foldl
  induction xs generalizing acc with
  | nil => simp
  | cons x xs ih => simp [ih]

/-- Only valid packed words decode to resources, so both kinds of index are nonnegative. -/
private theorem decodedIndex {word : Int} {c : CoroutineId}
    (eq : «starstream::decode_entry_resource» word = some c) :
    match c with
    | .Token i | .Utxo i => 0 ≤ i
    | .Coord _ => False := by
  unfold «starstream::decode_entry_resource» at eq
  simp only [«starstream::is_u32», Bool.not_eq_true', decide_eq_true_eq] at eq
  split_ifs at eq
  all_goals
    cases Option.some.inj eq
    change 0 ≤ word.tdiv «starstream::ID_TAG_STRIDE»
    exact Int.tdiv_nonneg (by simp_all) (by decide)

theorem ResourceTypes.beginExecution {s} (h : ResourceTypes s) (entered : s.state.curr_cid_phase ≠ .CtorEnterPending)
    (allocated : ∀ i, 0 ≤ i → i < s.state.next_utxo_id → CoroutineId.Utxo i ∈ s.state.enabled_methods)
    (ids : List Int)
    (loaded : ∀ i ∈ Quint.List.indices ids,
      (match Quint.List.nth (Quint.List.foldl ids [] fun slots word =>
          slots ++ [«starstream::decode_entry_resource» word]) i with
       | some resource => is_loaded_input (χ := FieldAbstractType ∅) resource (Theory.mk (events := ∅)) s
       | none => decide (Quint.List.nth ids i = «starstream::EMPTY_ENTRY_SLOT»)) = true) :
    TypedArguments s.state.token_type_ids s.state.enabled_methods (Quint.List.foldl ids [] fun slots word =>
      slots ++ [«starstream::decode_entry_resource» word]) := by
  rw [appendMap, List.nil_append] at loaded ⊢
  intro c mem
  obtain ⟨i, hit⟩ := List.getElem?_of_mem mem
  have lt : i < ids.length := by
    by_contra! bad
    rw [List.getElem?_eq_none (by simpa using bad)] at hit
    contradiction
  have guard := loaded i ((Quint.List.mem_indices ..).mpr ⟨by omega, by simpa [Quint.List.length]⟩)
  rw [Quint.List.nth_eq, ite_eq_right (by omega), Int.toNat_natCast, hit] at guard
  obtain ⟨word, _, eq⟩ := List.mem_map.mp mem
  refine ⟨?_, fun i e => by subst c; exact decodedIndex eq⟩
  constructor
  · rintro j rfl
    exact h.typed entered j (decodedIndex eq) (of_decide_eq_true guard)
  · rintro j rfl
    exact allocated j (decodedIndex eq) (of_decide_eq_true guard)

/-- Coordinator calls forward only values already held by the caller. -/
theorem TypedBindings.forward {types methods bindings} (h : TypedBindings types methods bindings)
    {α : Type} (args : List α) (kind : α → Int) (key : α → ResourceKey)
    (bound : ∀ arg ∈ args, kind arg ≠ 0 → key arg ∈ bindings ∧
      ∀ i, Quint.Map.get bindings (key arg) ≠ .Coord i) :
    TypedArguments types methods (Quint.List.foldl args [] fun acc arg =>
      acc ++ [if kind arg = 0 then none else some (Quint.Map.get bindings (key arg))]) := by
  rw [appendMap, List.nil_append]
  intro c mem
  obtain ⟨arg, present, eq⟩ := List.mem_map.mp mem
  split at eq
  · contradiction
  · next forwarded =>
      obtain ⟨member, target⟩ := bound arg present forwarded
      cases Option.some.inj eq
      exact ⟨h (key arg) member, target⟩

/-- EnterCall binds the incoming resource arguments in the callee's namespace. -/
theorem TypedBindings.enter {types methods bindings args} (h : TypedBindings types methods bindings)
    (typed : TypedArguments types methods args) (indices : List Int) (key : Int → ResourceKey) :
    TypedBindings types methods (Quint.List.foldl indices bindings fun acc i =>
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
      refine (typed _ ?_).1
      rw [Quint.List.nth_eq] at eq
      split at eq
      · contradiction
      · cases hit : args[i.toNat]? with
        | none => rw [hit] at eq; contradiction
        | some v => rw [hit] at eq; exact eq ▸ List.mem_of_getElem? hit

theorem TypedResource.enabled {types methods c} (h : TypedResource types methods c)
    (utxo : «starstream::is_utxo» c = true) : c ∈ methods := by
  cases c <;> first | contradiction | exact h.utxo _ rfl

theorem TypedResource.ofUtxo {types methods c} (utxo : «starstream::is_utxo» c = true)
    (enabled : c ∈ methods) : TypedResource types methods c :=
  ⟨(by rintro _ rfl; cases utxo), fun _ _ => enabled⟩

theorem ResourceTypes.top {s} (h : ResourceTypes s) (entered : s.state.curr_cid_phase ≠ .CtorEnterPending) :
    TypedResource s.state.token_type_ids s.state.enabled_methods («utils::last» s.state.instance_stack) := by
  by_cases len : 0 < s.state.instance_stack.length
  · apply h.ready entered
    apply Quint.List.nth_mem
    · unfold Quint.List.length; omega
    · omega
  · have empty : s.state.instance_stack = [] := List.eq_nil_of_length_eq_zero (by omega)
    rw [empty]
    exact .coord

theorem ResourceTypes.push {s t : SpecState} (h : ResourceTypes s) {target : CoroutineId}
    (entered : s.state.curr_cid_phase ≠ .CtorEnterPending)
    (tokens : t.state.next_token_id = s.state.next_token_id ∨
      (t.state.next_token_id = s.state.next_token_id + 1 ∧ t.state.curr_cid_phase = .CtorEnterPending ∧
        t.state.curr = .Token s.state.next_token_id))
    (types : t.state.token_type_ids = s.state.token_type_ids)
    (resolver : t.state.resource_resolver = s.state.resource_resolver)
    (args : TypedArguments s.state.token_type_ids s.state.enabled_methods t.state.pending_resources)
    (stack : t.state.instance_stack = s.state.instance_stack ++ [target])
    (more : ∀ k, k ∈ s.state.enabled_methods → k ∈ t.state.enabled_methods)
    (new : TypedResource s.state.token_type_ids t.state.enabled_methods target ∨
      (t.state.curr_cid_phase = .CtorEnterPending ∧ target = t.state.curr ∧ ∃ i, target = .Token i)) : ResourceTypes t := by
  refine ⟨?_, ?_, ?_, ?_⟩
  · rw [types]
    intro i lo hi
    by_cases old : i < s.state.next_token_id
    · exact .inl (h.typed entered i lo old)
    · obtain ⟨bump, phase, curr⟩ := tokens.resolve_left (by omega)
      exact .inr ⟨phase, curr.trans (congrArg CoroutineId.Token (by omega))⟩
  · rw [types, resolver]; exact fun k mem => (h.bindings k mem).extend more
  · rw [types]; exact fun x mem => ⟨(args x mem).1.extend more, (args x mem).2⟩
  rw [types, stack]
  intro c mem
  rcases List.mem_append.mp mem with old | last
  · exact Or.inl ((h.ready entered c old).extend more)
  · exact List.mem_singleton.mp last ▸ new

/-- Steps that leave the stack alone after constructor entry cannot expose an untyped token. -/
theorem ResourceTypes.move {s t : SpecState} (h : ResourceTypes s)
    (entered : s.state.curr_cid_phase ≠ .CtorEnterPending ∨ «starstream::is_utxo» s.state.curr = true)
    (tokens : t.state.next_token_id = s.state.next_token_id)
    (types : t.state.token_type_ids = s.state.token_type_ids)
    (resolver : TypedBindings s.state.token_type_ids s.state.enabled_methods t.state.resource_resolver)
    (args : TypedArguments s.state.token_type_ids s.state.enabled_methods t.state.pending_resources)
    (stack : t.state.instance_stack = s.state.instance_stack)
    (more : ∀ k, k ∈ s.state.enabled_methods → k ∈ t.state.enabled_methods) : ResourceTypes t := by
  refine ⟨?_, ?_, ?_, ?_⟩
  · rw [types, tokens]
    intro i lo hi
    left
    apply (h.allocated i lo hi).resolve_right
    rintro ⟨phase, eq⟩
    have utxo := entered.resolve_left fun ne => ne phase
    rw [eq] at utxo
    contradiction
  · rw [types]; exact fun k mem => (resolver k mem).extend more
  · rw [types]; exact fun x mem => ⟨(args x mem).1.extend more, (args x mem).2⟩
  rw [types, stack]
  intro c mem
  left
  rcases h.instances c mem with typed | ⟨phase, eq, i, token⟩
  · exact typed.extend more
  · have utxo := entered.resolve_left fun ne => ne phase
    rw [← eq, token] at utxo
    contradiction

end TraceRefinement
