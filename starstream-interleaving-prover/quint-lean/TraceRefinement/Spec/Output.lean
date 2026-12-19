import TraceRefinement.Spec.MethodLifecycle
import TraceRefinement.Spec.Storage

open Veil lean_bridge

namespace TraceRefinement

namespace OutputInvariant

/-- A constructor or method can temporarily have no ABI. Its body may be
suspended across calls and effect handling, but never across the transaction root. -/
def InBody (u c : CoroutineId) (p : CurrPhase) : Prop :=
  c = u ∧ Resting p ∧ p ≠ .EffectHandlerExecuting

def Suspended (u : CoroutineId) : List CallFrame → Prop
  | [] => False
  | f :: fs => f.caller ≠ .Coord 0 ∧ (InBody u f.caller f.saved_phase ∨ Suspended u fs)

/-- The UTXO is executing its own body or waiting for it to resume. -/
def Busy (s : SpecState) (i : Int) : Prop :=
  s.state.curr ≠ .Coord 0 ∧ (InBody (.Utxo i) s.state.curr s.state.curr_cid_phase ∨
    Suspended (.Utxo i) s.state.call_stack.reverse)

def Unfinished (s : SpecState) (i : Int) : Prop :=
  (s.state.tx_phase = .Loading ∧ i = s.state.next_utxo_id - 1) ∨ Busy s i

end OutputInvariant

open OutputInvariant

/-- The count RAM distinguishes consumed outputs once execution has ended.
The last input may still need preloading, and active bodies may still register. -/
def OutputInvariant (s : SpecState) : Prop :=
  ∀ i, 0 ≤ i → i < s.state.next_utxo_id →
    CoroutineId.Utxo i ∈ s.state.enabled_methods ∧
    0 ≤ Quint.Map.get s.state.abi_method_count (.Utxo i) ∧
    (Quint.Map.get s.state.abi_method_count (.Utxo i) = 0 ↔
      Quint.Map.get s.state.enabled_methods (.Utxo i) = Quint.Set.ofList []) ∧
    (Quint.Map.get s.state.abi_method_count (.Utxo i) = 0 →
      (Quint.Map.get s.state.utxo_lifecycle (.Utxo i) = .Consumed ∨ Unfinished s i))

namespace OutputInvariant

variable {s t : SpecState}

theorem consumed (h : OutputInvariant s) (life : MethodLifecycle s)
    (running : s.state.tx_phase = .Running)
    (root : s.state.curr = .Coord 0) {i} (lo : 0 ≤ i) (hi : i < s.state.next_utxo_id)
    (zero : Quint.Map.get s.state.abi_method_count (.Utxo i) = 0) :
    CoroutineId.Utxo i ∈ s.state.utxo_lifecycle ∧
      Quint.Map.get s.state.utxo_lifecycle (.Utxo i) = .Consumed := by
  obtain ⟨mem, _, _, status⟩ := h i lo hi
  refine ⟨(life _ mem).1, (status zero).resolve_right ?_⟩
  rintro (⟨off, _⟩ | ⟨active, _⟩)
  · cases off.symm.trans running
  · exact active root

/-- Even duplicate registrations leave a nonempty set. A positive count
therefore witnesses a live UTXO through the method lifecycle invariant. -/
theorem live (h : OutputInvariant s) (life : MethodLifecycle s)
    {i} (lo : 0 ≤ i) (hi : i < s.state.next_utxo_id)
    (positive : 0 < Quint.Map.get s.state.abi_method_count (.Utxo i)) :
    CoroutineId.Utxo i ∈ s.state.utxo_lifecycle ∧
      Quint.Map.get s.state.utxo_lifecycle (.Utxo i) = .Live := by
  obtain ⟨mem, _, empty, _⟩ := h i lo hi
  obtain ⟨known, status⟩ := life _ mem
  exact ⟨known, status (.inr (fun e => (Int.ne_of_gt positive) (empty.mpr e)))⟩

theorem insertedNonempty (xs : Quint.Set String) (method : String) :
    «utils::insert» xs method ≠ Quint.Set.ofList [] := by
  have mem : method ∈ «utils::insert» xs method := by
    simp [«utils::insert», Quint.Set.union, Quint.Set.ofList]
  intro eq
  rw [eq] at mem
  simp [Quint.Set.ofList] at mem

private theorem lastNonempty {i} (lo : 0 ≤ i) (eq : i = s.state.next_utxo_id - 1)
    (abi : lastInputHasAbi s = true) :
    Quint.Map.get s.state.enabled_methods (.Utxo i) ≠ Quint.Set.ofList [] := by
  intro empty
  rw [eq] at empty
  rw [abiState] at abi
  simp [show s.state.next_utxo_id ≠ 0 by omega, empty, «utils::is_empty_set», Quint.Set.size, Quint.Set.ofList] at abi

theorem keep (h : OutputInvariant s)
    (next : t.state.next_utxo_id = s.state.next_utxo_id)
    (methods : t.state.enabled_methods = s.state.enabled_methods)
    (counts : t.state.abi_method_count = s.state.abi_method_count)
    (life : t.state.utxo_lifecycle = s.state.utxo_lifecycle)
    (loading : (s.state.tx_phase = .Loading → t.state.tx_phase = .Loading) ∨ lastInputHasAbi s = true)
    (move : ∀ i, Busy s i → Busy t i) : OutputInvariant t := by
  unfold OutputInvariant
  rw [next, methods, counts, life]
  intro i lo hi
  obtain ⟨mem, pos, empty, zero⟩ := h i lo hi
  refine ⟨mem, pos, empty, fun z => (zero z).imp_right ?_⟩
  rintro (⟨off, eq⟩ | active)
  · rcases loading with same | abi
    · exact .inl ⟨same off, by rw [next, eq]⟩
    · exact (lastNonempty lo eq abi (empty.mp z)).elim
  · exact .inr (move i active)

theorem push {frame : CallFrame} (live : t.state.curr ≠ .Coord 0)
    (stack : t.state.call_stack = s.state.call_stack ++ [frame])
    (caller : frame.caller = s.state.curr) (phase : frame.saved_phase = s.state.curr_cid_phase) :
    ∀ i, Busy s i → Busy t i := by
  intro i active
  refine ⟨live, .inr ?_⟩
  simp only [stack, List.reverse_append, List.reverse_singleton, List.singleton_append, Suspended, caller, phase]
  exact active

theorem move (curr : t.state.curr = s.state.curr) (stack : t.state.call_stack = s.state.call_stack)
    (body : Resting t.state.curr_cid_phase ∧ t.state.curr_cid_phase ≠ .EffectHandlerExecuting) :
    ∀ i, Busy s i → Busy t i := by
  intro i active
  unfold Busy
  rw [curr, stack]
  exact ⟨active.1, active.2.imp_left (fun old => ⟨old.1, body⟩)⟩

/-- Appending makes the count positive. Yield clears it only for the running body. -/
theorem update (h : OutputInvariant s) {c xs n}
    (methods : t.state.enabled_methods = Quint.Map.put s.state.enabled_methods c xs)
    (counts : t.state.abi_method_count = Quint.Map.put s.state.abi_method_count c n)
    (life : t.state.utxo_lifecycle = s.state.utxo_lifecycle)
    (next : t.state.next_utxo_id = s.state.next_utxo_id) (tx : t.state.tx_phase = s.state.tx_phase)
    (move : ∀ i, Busy s i → Busy t i)
    (change : (n = Quint.Map.get s.state.abi_method_count c + 1 ∧ xs ≠ Quint.Set.ofList []) ∨
      (n = 0 ∧ xs = Quint.Set.ofList [] ∧ t.state.curr = c ∧ t.state.curr_cid_phase = .Registering)) :
    OutputInvariant t := by
  unfold OutputInvariant
  rw [next, methods, counts, life]
  intro i lo hi
  obtain ⟨mem, pos, empty, zero⟩ := h i lo hi
  refine ⟨putKeeps mem, ?_⟩
  by_cases eq : c = .Utxo i
  · rw [eq, Quint.Map.get_put_self, Quint.Map.get_put_self]
    rcases change with ⟨add, nonempty⟩ | ⟨rfl, cleared, curr, phase⟩
    · rw [eq] at add
      exact ⟨by omega, iff_of_false (by omega) nonempty, fun z => by omega⟩
    · refine ⟨by decide, iff_of_true rfl cleared, fun _ => .inr (.inr ?_)⟩
      unfold Busy
      rw [curr, eq, phase]
      exact ⟨by simp, .inl ⟨rfl, by simp [Resting], by decide⟩⟩
  · rw [Quint.Map.get_put_of_ne _ eq, Quint.Map.get_put_of_ne _ eq]
    refine ⟨pos, empty, fun z => (zero z).imp_right ?_⟩
    exact Or.imp (by rw [tx, next]; exact id) (move i)

/-- Loading and construction allocate the next index with an empty ABI. -/
theorem allocate (h : OutputInvariant s)
    (methods : t.state.enabled_methods = Quint.Map.put s.state.enabled_methods (.Utxo s.state.next_utxo_id) (Quint.Set.ofList []))
    (counts : t.state.abi_method_count = Quint.Map.put s.state.abi_method_count (.Utxo s.state.next_utxo_id) 0)
    (life : t.state.utxo_lifecycle = Quint.Map.put s.state.utxo_lifecycle (.Utxo s.state.next_utxo_id) .Live)
    (next : t.state.next_utxo_id = s.state.next_utxo_id + 1)
    (ready : s.state.tx_phase ≠ .Loading ∨ lastInputHasAbi s = true)
    (move : ∀ i, Busy s i → Busy t i)
    (fresh : Unfinished t s.state.next_utxo_id) : OutputInvariant t := by
  unfold OutputInvariant
  rw [next, methods, counts, life]
  intro i lo hi
  by_cases same : i = s.state.next_utxo_id
  · subst i
    rw [Quint.Map.get_put_self, Quint.Map.get_put_self]
    exact ⟨Std.ExtTreeMap.mem_insert_self, by decide, iff_of_true rfl rfl, fun _ => .inr fresh⟩
  have ne : CoroutineId.Utxo s.state.next_utxo_id ≠ .Utxo i := by simp [Ne.symm same]
  rw [Quint.Map.get_put_of_ne _ ne, Quint.Map.get_put_of_ne _ ne, Quint.Map.get_put_of_ne _ ne]
  obtain ⟨mem, pos, empty, zero⟩ := h i lo (by omega)
  refine ⟨putKeeps mem, pos, empty, fun z => (zero z).imp_right ?_⟩
  rintro (⟨off, eq⟩ | active)
  · exact (lastNonempty lo eq (ready.resolve_left (fun run => run off)) (empty.mp z)).elim
  · exact .inr (move i active)

theorem pop (h : OutputInvariant s) (nonempty : 0 < s.state.call_stack.length)
    (returned : Returned s.state.curr_cid_phase)
    (stack : t.state.call_stack = s.state.call_stack.take (s.state.call_stack.length - 1))
    (curr : t.state.curr = («utils::last» s.state.call_stack).caller)
    (phase : t.state.curr_cid_phase = («utils::last» s.state.call_stack).saved_phase)
    (next : t.state.next_utxo_id = s.state.next_utxo_id)
    (methods : t.state.enabled_methods = s.state.enabled_methods)
    (counts : t.state.abi_method_count = s.state.abi_method_count)
    (life : t.state.utxo_lifecycle = s.state.utxo_lifecycle)
    (tx : t.state.tx_phase = s.state.tx_phase) : OutputInvariant t := by
  refine h.keep next methods counts life (.inl (fun l => tx.trans l)) ?_
  intro i active
  have old := active.2.resolve_left (fun body => body.2.1.running returned)
  rw [← snoc nonempty, List.reverse_append, List.reverse_singleton, List.singleton_append, Suspended] at old
  unfold Busy
  rw [curr, phase, stack]
  exact old

private theorem result {u : CoroutineId} (nonempty : 0 < s.state.call_stack.length)
    (value : List Int) (stack : t.state.call_stack = s.state.call_stack.set (s.state.call_stack.length - 1)
      { «utils::last» s.state.call_stack with expected_result := value })
    (old : Suspended u s.state.call_stack.reverse) :
    («utils::last» s.state.call_stack).caller ≠ .Coord 0 ∧ Suspended u t.state.call_stack.reverse := by
  rw [← snoc nonempty, List.reverse_append, List.reverse_singleton, List.singleton_append, Suspended] at old
  rw [stack, setLast nonempty, List.reverse_append, List.reverse_singleton, List.singleton_append, Suspended]
  exact ⟨old.1, old⟩

theorem exit (h : OutputInvariant s) (nonempty : 0 < s.state.call_stack.length)
    (handler : s.state.curr_cid_phase = .EffectHandlerExecuting) (value : List Int) :
    OutputInvariant (afterExit s value) := by
  refine h.keep rfl rfl rfl rfl (.inl id) ?_
  intro i active
  have old := active.2.resolve_left (fun body => body.2.2 handler)
  exact ⟨active.1, .inr (result nonempty value (stackAfterExit s value) old).2⟩

/-- Return consumes the current UTXO if it registered nothing. Other
unfinished bodies are still suspended below the returning frame. -/
theorem finish (h : OutputInvariant s) (nonempty : 0 < s.state.call_stack.length)
    (value : List Int) : OutputInvariant (afterReturn s value) := by
  intro i lo hi
  obtain ⟨mem, pos, empty, zero⟩ := h i lo hi
  refine ⟨mem, pos, empty, fun z => ?_⟩
  by_cases same : s.state.curr = .Utxo i
  · left
    simp only [afterReturn, same, «starstream::is_utxo», (empty.mp z), ↓reduceIte, Quint.Map.get_put_self]
  rcases zero z with dead | loading | active
  · left
    simp only [afterReturn]
    split
    · rw [Quint.Map.get_put_of_ne _ same]; exact dead
    · exact dead
  · exact .inr (.inl loading)
  · have old := active.2.resolve_left (fun body => same body.1)
    obtain ⟨live, saved⟩ := result nonempty value (stackAfterReturn s value) old
    exact .inr (.inr ⟨live, .inr saved⟩)

end OutputInvariant
end TraceRefinement
