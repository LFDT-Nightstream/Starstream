import TraceRefinement.Spec.MethodLifecycle
import TraceRefinement.Spec.Storage

open Starstream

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
  s.curr ≠ .Coord 0 ∧ (InBody (.Utxo i) s.curr s.curr_cid_phase ∨
    Suspended (.Utxo i) s.call_stack.reverse)

def Unfinished (s : SpecState) (i : Int) : Prop :=
  (s.tx_phase = .Loading ∧ i = s.next_utxo_id - 1) ∨ Busy s i

end OutputInvariant

open OutputInvariant

/-- The count RAM distinguishes consumed outputs once execution has ended.
The last input may still need preloading, and active bodies may still register. -/
def OutputInvariant (s : SpecState) : Prop :=
  ∀ i, 0 ≤ i → i < s.next_utxo_id →
    CoroutineId.Utxo i ∈ s.enabled_methods ∧
    0 ≤ Table.get s.abi_method_count (.Utxo i) ∧
    (Table.get s.abi_method_count (.Utxo i) = 0 ↔
      Table.get s.enabled_methods (.Utxo i) = (∅ : Std.ExtHashSet _)) ∧
    (Table.get s.abi_method_count (.Utxo i) = 0 →
      (Table.get s.utxo_lifecycle (.Utxo i) = .Consumed ∨ Unfinished s i))

namespace OutputInvariant

variable {s t : SpecState}

theorem consumed (h : OutputInvariant s) (life : MethodLifecycle s)
    (running : s.tx_phase = .Running)
    (root : s.curr = .Coord 0) {i} (lo : 0 ≤ i) (hi : i < s.next_utxo_id)
    (zero : Table.get s.abi_method_count (.Utxo i) = 0) :
    CoroutineId.Utxo i ∈ s.utxo_lifecycle ∧
      Table.get s.utxo_lifecycle (.Utxo i) = .Consumed := by
  obtain ⟨mem, _, _, status⟩ := h i lo hi
  refine ⟨(life _ mem).1, (status zero).resolve_right ?_⟩
  rintro (⟨off, _⟩ | ⟨active, _⟩)
  · cases off.symm.trans running
  · exact active root

/-- Even duplicate registrations leave a nonempty set. A positive count
therefore witnesses a live UTXO through the method lifecycle invariant. -/
theorem live (h : OutputInvariant s) (life : MethodLifecycle s)
    {i} (lo : 0 ≤ i) (hi : i < s.next_utxo_id)
    (positive : 0 < Table.get s.abi_method_count (.Utxo i)) :
    CoroutineId.Utxo i ∈ s.utxo_lifecycle ∧
      Table.get s.utxo_lifecycle (.Utxo i) = .Live := by
  obtain ⟨mem, _, empty, _⟩ := h i lo hi
  obtain ⟨known, status⟩ := life _ mem
  exact ⟨known, status (.inr (fun e => (Int.ne_of_gt positive) (empty.mpr e)))⟩

theorem insertedNonempty (xs : Std.ExtHashSet EventIdentity) (method : EventIdentity) :
    Std.ExtHashSet.insert xs method ≠ (∅ : Std.ExtHashSet _) := by
  have mem : method ∈ Std.ExtHashSet.insert xs method := by
    simp
  intro eq
  rw [eq] at mem
  simp at mem

private theorem lastNonempty {i} (lo : 0 ≤ i) (eq : i = s.next_utxo_id - 1)
    (abi : lastInputHasAbi s = true) :
    Table.get s.enabled_methods (.Utxo i) ≠ (∅ : Std.ExtHashSet _) := by
  intro empty
  rw [eq] at empty
  rw [abiState] at abi
  simp [show s.next_utxo_id ≠ 0 by omega, empty] at abi

theorem keep (h : OutputInvariant s)
    (next : t.next_utxo_id = s.next_utxo_id)
    (methods : t.enabled_methods = s.enabled_methods)
    (counts : t.abi_method_count = s.abi_method_count)
    (life : t.utxo_lifecycle = s.utxo_lifecycle)
    (loading : (s.tx_phase = .Loading → t.tx_phase = .Loading) ∨ lastInputHasAbi s = true)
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

theorem push {frame : CallFrame} (live : t.curr ≠ .Coord 0)
    (stack : t.call_stack = s.call_stack ++ [frame])
    (caller : frame.caller = s.curr) (phase : frame.saved_phase = s.curr_cid_phase) :
    ∀ i, Busy s i → Busy t i := by
  intro i active
  refine ⟨live, .inr ?_⟩
  simp only [stack, List.reverse_append, List.reverse_singleton, List.singleton_append, Suspended, caller, phase]
  exact active

theorem move (curr : t.curr = s.curr) (stack : t.call_stack = s.call_stack)
    (body : Resting t.curr_cid_phase ∧ t.curr_cid_phase ≠ .EffectHandlerExecuting) :
    ∀ i, Busy s i → Busy t i := by
  intro i active
  unfold Busy
  rw [curr, stack]
  exact ⟨active.1, active.2.imp_left (fun old => ⟨old.1, body⟩)⟩

/-- Appending makes the count positive. Yield clears it only for the running body. -/
theorem update (h : OutputInvariant s) {c xs n}
    (methods : t.enabled_methods = Std.ExtHashMap.insert s.enabled_methods c xs)
    (counts : t.abi_method_count = Std.ExtHashMap.insert s.abi_method_count c n)
    (life : t.utxo_lifecycle = s.utxo_lifecycle)
    (next : t.next_utxo_id = s.next_utxo_id) (tx : t.tx_phase = s.tx_phase)
    (move : ∀ i, Busy s i → Busy t i)
    (change : (n = Table.get s.abi_method_count c + 1 ∧ xs ≠ (∅ : Std.ExtHashSet _)) ∨
      (n = 0 ∧ xs = (∅ : Std.ExtHashSet _) ∧ t.curr = c ∧ t.curr_cid_phase = .Registering)) :
    OutputInvariant t := by
  unfold OutputInvariant
  rw [next, methods, counts, life]
  intro i lo hi
  obtain ⟨mem, pos, empty, zero⟩ := h i lo hi
  refine ⟨putKeeps mem, ?_⟩
  by_cases eq : c = .Utxo i
  · rw [eq, Table.get_put_self, Table.get_put_self]
    rcases change with ⟨add, nonempty⟩ | ⟨rfl, cleared, curr, phase⟩
    · rw [eq] at add
      exact ⟨by omega, iff_of_false (by omega) nonempty, fun z => by omega⟩
    · refine ⟨by decide, iff_of_true rfl cleared, fun _ => .inr (.inr ?_)⟩
      unfold Busy
      rw [curr, eq, phase]
      exact ⟨by simp, .inl ⟨rfl, by simp [Resting], by decide⟩⟩
  · rw [Table.get_put_of_ne _ eq, Table.get_put_of_ne _ eq]
    refine ⟨pos, empty, fun z => (zero z).imp_right ?_⟩
    exact Or.imp (by rw [tx, next]; exact id) (move i)

/-- Loading and construction allocate the next index with an empty ABI. -/
theorem allocate (h : OutputInvariant s)
    (methods : t.enabled_methods = Std.ExtHashMap.insert s.enabled_methods (.Utxo s.next_utxo_id) ((∅ : Std.ExtHashSet _)))
    (counts : t.abi_method_count = Std.ExtHashMap.insert s.abi_method_count (.Utxo s.next_utxo_id) 0)
    (life : t.utxo_lifecycle = Std.ExtHashMap.insert s.utxo_lifecycle (.Utxo s.next_utxo_id) .Live)
    (next : t.next_utxo_id = s.next_utxo_id + 1)
    (ready : s.tx_phase ≠ .Loading ∨ lastInputHasAbi s = true)
    (move : ∀ i, Busy s i → Busy t i)
    (fresh : Unfinished t s.next_utxo_id) : OutputInvariant t := by
  unfold OutputInvariant
  rw [next, methods, counts, life]
  intro i lo hi
  by_cases same : i = s.next_utxo_id
  · subst i
    rw [Table.get_put_self, Table.get_put_self]
    exact ⟨Std.ExtHashMap.mem_insert_self, by decide, iff_of_true rfl rfl, fun _ => .inr fresh⟩
  have ne : CoroutineId.Utxo s.next_utxo_id ≠ .Utxo i := by simp [Ne.symm same]
  rw [Table.get_put_of_ne _ ne, Table.get_put_of_ne _ ne, Table.get_put_of_ne _ ne]
  obtain ⟨mem, pos, empty, zero⟩ := h i lo (by omega)
  refine ⟨putKeeps mem, pos, empty, fun z => (zero z).imp_right ?_⟩
  rintro (⟨off, eq⟩ | active)
  · exact (lastNonempty lo eq (ready.resolve_left (fun run => run off)) (empty.mp z)).elim
  · exact .inr (move i active)

theorem pop (h : OutputInvariant s) (nonempty : 0 < s.call_stack.length)
    (returned : Returned s.curr_cid_phase)
    (stack : t.call_stack = s.call_stack.take (s.call_stack.length - 1))
    (curr : t.curr = (Slots.last s.call_stack).caller)
    (phase : t.curr_cid_phase = (Slots.last s.call_stack).saved_phase)
    (next : t.next_utxo_id = s.next_utxo_id)
    (methods : t.enabled_methods = s.enabled_methods)
    (counts : t.abi_method_count = s.abi_method_count)
    (life : t.utxo_lifecycle = s.utxo_lifecycle)
    (tx : t.tx_phase = s.tx_phase) : OutputInvariant t := by
  refine h.keep next methods counts life (.inl (fun l => tx.trans l)) ?_
  intro i active
  have old := active.2.resolve_left (fun body => body.2.1.running returned)
  rw [← snoc nonempty, List.reverse_append, List.reverse_singleton, List.singleton_append, Suspended] at old
  unfold Busy
  rw [curr, phase, stack]
  exact old

private theorem result {u : CoroutineId} (nonempty : 0 < s.call_stack.length)
    (value : List Int) (stack : t.call_stack = s.call_stack.set (s.call_stack.length - 1)
      { Slots.last s.call_stack with expected_result := value })
    (old : Suspended u s.call_stack.reverse) :
    (Slots.last s.call_stack).caller ≠ .Coord 0 ∧ Suspended u t.call_stack.reverse := by
  rw [← snoc nonempty, List.reverse_append, List.reverse_singleton, List.singleton_append, Suspended] at old
  rw [stack, setLast nonempty, List.reverse_append, List.reverse_singleton, List.singleton_append, Suspended]
  exact ⟨old.1, old⟩

theorem exit (h : OutputInvariant s) (nonempty : 0 < s.call_stack.length)
    (handler : s.curr_cid_phase = .EffectHandlerExecuting) (value : List Int) :
    OutputInvariant (afterExit s value) := by
  refine h.keep rfl rfl rfl rfl (.inl id) ?_
  intro i active
  have old := active.2.resolve_left (fun body => body.2.2 handler)
  exact ⟨active.1, .inr (result nonempty value (stackAfterExit s value) old).2⟩

/-- Return consumes the current UTXO if it registered nothing. Other
unfinished bodies are still suspended below the returning frame. -/
theorem finish (h : OutputInvariant s) (nonempty : 0 < s.call_stack.length)
    (value : List Int) : OutputInvariant (afterReturn s value) := by
  intro i lo hi
  obtain ⟨mem, pos, empty, zero⟩ := h i lo hi
  refine ⟨mem, pos, empty, fun z => ?_⟩
  by_cases same : s.curr = .Utxo i
  · left
    simp only [afterReturn, same, is_utxo, (empty.mp z), ↓reduceIte, Table.get_put_self]
  rcases zero z with dead | loading | active
  · left
    simp only [afterReturn]
    split
    · rw [Table.get_put_of_ne _ same]; exact dead
    · exact dead
  · exact .inr (.inl loading)
  · have old := active.2.resolve_left (fun body => same body.1)
    obtain ⟨live, saved⟩ := result nonempty value (stackAfterReturn s value) old
    exact .inr (.inr ⟨live, .inr saved⟩)

end OutputInvariant
end TraceRefinement
