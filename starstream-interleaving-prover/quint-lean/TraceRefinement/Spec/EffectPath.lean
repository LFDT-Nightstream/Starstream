import TraceRefinement.Spec.EffectActions

open lean_bridge

namespace TraceRefinement

/-- The visible head has at least as many allocated ancestors (including itself)
as there are locally owned scopes. A zero-depth invocation can inherit any head. -/
inductive LocalScopes : List EffectScope → Option Int → Int → Prop
  | base (arena head) : LocalScopes arena head 0
  | push {arena : List EffectScope} {head : Nat} {n : Int} (scope : EffectScope) (atHead : arena[head]? = some scope)
      (rest : LocalScopes arena scope.parent n) : LocalScopes arena (some (head : Int)) (n+1)

theorem LocalScopes.positive {arena head n} (path : LocalScopes arena head n) (positive : 0 < n) :
    ∃ i : Nat, head = some (i : Int) ∧ i < arena.length := by
  cases path with
  | base => omega
  | push _ atHead _ => exact ⟨_, rfl, List.getElem?_eq_some_iff.mp atHead |>.choose⟩

theorem LocalScopes.pop {arena i n} (path : LocalScopes arena (some i) n) (positive : 0 < n) :
    LocalScopes arena (Quint.List.nth arena i).parent (n-1) := by
  cases path with
  | base => omega
  | @push j k scope atHead rest =>
    simpa [Quint.List.nth, List.getD, atHead, show ¬(j : Int) < 0 by omega] using rest

/-- Updating registrations leaves every parent link in the local path usable. -/
theorem LocalScopes.transport {a b : List EffectScope} {head n} (path : LocalScopes a head n)
    (same : ∀ (i : Nat) (node : EffectScope), a[i]? = some node → ∃ node' : EffectScope, b[i]? = some node' ∧ node'.parent = node.parent) :
    LocalScopes b head n := by
  induction path with
  | base => exact .base _ _
  | push node lookup _ ih =>
    obtain ⟨node', h, parent⟩ := same _ _ lookup
    exact .push node' h (parent ▸ ih)

/-- Allocating a scope keeps every older node. -/
theorem pushKeeps (s : SpecState) (id : Int) (i : Nat) (node : EffectScope)
    (lookup : s.state.effect_arena[i]? = some node) :
    ∃ node' : EffectScope, (afterPush s id).state.effect_arena[i]? = some node' ∧ node'.parent = node.parent := by
  have lt := (List.getElem?_eq_some_iff.mp lookup).choose
  exact ⟨node, by simpa [afterPush, List.getElem?_append_left lt] using lookup, rfl⟩

/-- Registering an effect changes one node's effect set and no parent link. -/
theorem addKeeps (s : SpecState) (i : Nat) (effect : String) (j : Nat) (node : EffectScope)
    (lookup : s.state.effect_arena[j]? = some node) :
    ∃ node' : EffectScope, (afterAdd s i effect).state.effect_arena[j]? = some node' ∧ node'.parent = node.parent := by
  by_cases same : j = i
  · subst j
    have lt := (List.getElem?_eq_some_iff.mp lookup).choose
    have old : Quint.List.nth s.state.effect_arena (i : Int) = node := by
      simp [Quint.List.nth, List.getD, lookup, show ¬(i : Int) < 0 by omega]
    exact ⟨{node with effects := «utils::insert» node.effects effect},
      by simp [afterAdd, Quint.List.replaceAt, lt, old], rfl⟩
  · exact ⟨node, by simpa [afterAdd, Quint.List.replaceAt, List.getElem?_set, same, Ne.symm same] using lookup, rfl⟩

theorem LocalScopes.allocate {s : SpecState} (id : Int)
    (path : LocalScopes s.state.effect_arena s.state.effect_head s.state.effect_local_depth) :
    LocalScopes (afterPush s id).state.effect_arena (afterPush s id).state.effect_head
      (afterPush s id).state.effect_local_depth := by
  apply LocalScopes.push (head := s.state.effect_arena.length) (scope := {
    parent := s.state.effect_head, owner := s.state.curr, frame_id := id, effects := Quint.Set.ofList [] })
  · simp [afterPush]
  · exact path.transport (pushKeeps s id)

theorem LocalScopes.register {s : SpecState} (i : Nat) (effect : String)
    (path : LocalScopes s.state.effect_arena s.state.effect_head s.state.effect_local_depth) :
    LocalScopes (afterAdd s i effect).state.effect_arena s.state.effect_head s.state.effect_local_depth :=
  path.transport (addKeeps s i effect)

/-- `head` sits exactly `n` allocated scopes above `base`. -/
inductive Above (arena : List EffectScope) (base : Option Int) : Option Int → Int → Prop
  | here : Above arena base base 0
  | push {head : Nat} {n : Int} (scope : EffectScope) (atHead : arena[head]? = some scope) (nonneg : 0 ≤ n)
      (rest : Above arena base scope.parent n) : Above arena base (some (head : Int)) (n+1)

theorem Above.nonneg {arena base head n} (path : Above arena base head n) : 0 ≤ n := by
  cases path <;> omega

/-- With no scope of its own open, an invocation sees the head it started with. -/
theorem Above.grounded {arena base head n} (path : Above arena base head n) (zero : n = 0) : head = base := by
  cases path with
  | here => rfl
  | push _ _ nonneg _ => omega

theorem Above.pop {arena base i n} (path : Above arena base (some i) n) (positive : 0 < n) :
    Above arena base (Quint.List.nth arena i).parent (n-1) := by
  cases path with
  | here => omega
  | @push j k scope atHead nonneg rest =>
    simpa [Quint.List.nth, List.getD, atHead, show ¬(j : Int) < 0 by omega] using rest

theorem Above.transport {a b : List EffectScope} {base head n} (path : Above a base head n)
    (same : ∀ (i : Nat) (node : EffectScope), a[i]? = some node → ∃ node' : EffectScope, b[i]? = some node' ∧ node'.parent = node.parent) :
    Above b base head n := by
  induction path with
  | here => exact .here
  | push node lookup nonneg _ ih =>
    obtain ⟨node', h, parent⟩ := same _ _ lookup
    exact .push node' h nonneg (parent ▸ ih)

theorem Above.allocate {s : SpecState} {base} (id : Int)
    (path : Above s.state.effect_arena base s.state.effect_head s.state.effect_local_depth) :
    Above (afterPush s id).state.effect_arena base (afterPush s id).state.effect_head
      (afterPush s id).state.effect_local_depth := by
  apply Above.push (head := s.state.effect_arena.length) (scope := {
    parent := s.state.effect_head, owner := s.state.curr, frame_id := id, effects := Quint.Set.ofList [] })
  · simp [afterPush]
  · exact path.nonneg
  · exact path.transport (pushKeeps s id)

/-- The visible head and every stored parent link name an allocated node. This is an
invariant of the abstract arena alone: memory cannot supply it, because a readable cell
need not belong to an allocated scope. Part of `WellFormed`. -/
structure ArenaLinks (arena : List EffectScope) (head : Option Int) : Prop where
  visible : ∀ i, head = some i → 0 ≤ i ∧ i < (arena.length : Int)
  stored : ∀ node ∈ arena, ∀ i, node.parent = some i → 0 ≤ i ∧ i < (arena.length : Int)

/-- Moving to the parent of an allocated node keeps the head inside the arena. -/
theorem ArenaLinks.parent {arena head} (links : ArenaLinks arena head) {i : Nat} {node : EffectScope}
    (lookup : arena[i]? = some node) : ArenaLinks arena node.parent :=
  ⟨links.stored node (List.mem_of_getElem? lookup), links.stored⟩

theorem ArenaLinks.allocate {s : SpecState} (id : Int)
    (links : ArenaLinks s.state.effect_arena s.state.effect_head) :
    ArenaLinks (afterPush s id).state.effect_arena (afterPush s id).state.effect_head := by
  constructor
  · intro i hi
    have eq : (s.state.effect_arena.length : Int) = i := by
      simpa [afterPush, Quint.List.length] using hi
    simp [afterPush]
    omega
  · intro node member i parent
    simp only [afterPush, List.mem_append, List.mem_singleton] at member
    have inside : 0 ≤ i ∧ i < (s.state.effect_arena.length : Int) := by
      rcases member with old | rfl
      · exact links.stored node old i parent
      · exact links.visible i parent
    simp [afterPush]
    omega

theorem ArenaLinks.register {s : SpecState} (i : Nat) (effect : String)
    (links : ArenaLinks s.state.effect_arena s.state.effect_head) :
    ArenaLinks (afterAdd s i effect).state.effect_arena s.state.effect_head := by
  have size : (afterAdd s i effect).state.effect_arena.length = s.state.effect_arena.length := by
    simp [afterAdd, Quint.List.replaceAt]
  constructor
  · intro j hj
    rw [size]
    exact links.visible j hj
  · intro node member j parent
    rw [size]
    obtain ⟨k, lookup⟩ := List.getElem?_of_mem member
    by_cases same : k = i
    · subst k
      have lt : i < s.state.effect_arena.length := size ▸ (List.getElem?_eq_some_iff.mp lookup).choose
      have old : Quint.List.nth s.state.effect_arena (i : Int) = s.state.effect_arena[i] := by
        simp [Quint.List.nth, List.getD_eq_getElem?_getD, lt, show ¬(i : Int) < 0 by omega]
      have eq : node = { s.state.effect_arena[i] with
          effects := «utils::insert» s.state.effect_arena[i].effects effect } := by
        simpa [afterAdd, Quint.List.replaceAt, lt, old] using lookup.symm
      subst node
      exact links.stored _ (List.getElem_mem lt) j parent
    · have unchanged : s.state.effect_arena[k]? = some node := by
        simpa [afterAdd, Quint.List.replaceAt, List.getElem?_set, same, Ne.symm same] using lookup
      exact links.stored node (List.mem_of_getElem? unchanged) j parent

/-- The callee of the top frame is done and its result waits for the caller. -/
def Returned (phase : CurrPhase) : Prop :=
  phase = .EffectResumePending ∨ phase = .CallResultPending ∨ phase = .NewResourceHandlePending

/-- A phase a frame may have saved: its caller was not itself waiting for a handler search, a
resume or a call result. -/
def Resting (phase : CurrPhase) : Prop :=
  phase ≠ .EffectHandlerPending ∧ phase ≠ .EffectResumePending ∧ phase ≠ .CallResultPending ∧
    phase ≠ .NewResourceHandlePending

/-- A phase in which the coroutine has entered its body. A frame is pushed from such a phase, so a
frame never saves `CtorEnterPending` or `CallEnterPending`: those hold only between a call and
the callee's entry. -/
def Entered (phase : CurrPhase) : Prop :=
  phase ≠ .CtorEnterPending ∧ phase ≠ .CallEnterPending

theorem Resting.running {phase : CurrPhase} (resting : Resting phase) : ¬Returned phase :=
  fun returned => returned.elim resting.2.1 fun h => h.elim resting.2.2.1 resting.2.2.2

/-- What a frame saved when it was pushed: an effect context that is still valid in the arena,
with no local scopes if the caller is a token. -/
structure SavedContext (arena : List EffectScope) (frame : CallFrame) : Prop where
  idle : ∀ i, frame.caller = .Token i → frame.saved_effect_depth = 0
  head : ∀ i, frame.saved_effect_head = some i → 0 ≤ i ∧ i < (arena.length : Int)
  scopes : LocalScopes arena frame.saved_effect_head frame.saved_effect_depth

/-- Every frame on the call stack saved a resting phase of an entered coroutine, and a valid
context. -/
def SavedFrames (arena : List EffectScope) (stack : List CallFrame) : Prop :=
  ∀ frame ∈ stack, (Resting frame.saved_phase ∧ Entered frame.saved_phase) ∧ SavedContext arena frame

theorem SavedFrames.transport {a b : List EffectScope} {stack} (saved : SavedFrames a stack)
    (grows : a.length ≤ b.length)
    (same : ∀ (i : Nat) (node : EffectScope), a[i]? = some node → ∃ node' : EffectScope, b[i]? = some node' ∧ node'.parent = node.parent) :
    SavedFrames b stack := by
  intro frame member
  refine ⟨(saved frame member).1, ?_⟩
  obtain ⟨caller, head, scopes⟩ := (saved frame member).2
  exact ⟨caller, fun i hi => ⟨(head i hi).1, by have := (head i hi).2; omega⟩, scopes.transport same⟩

theorem SavedFrames.allocate {s : SpecState} (id : Int)
    (saved : SavedFrames s.state.effect_arena s.state.call_stack) :
    SavedFrames (afterPush s id).state.effect_arena s.state.call_stack :=
  saved.transport (by simp [afterPush]) (pushKeeps s id)

theorem SavedFrames.register {s : SpecState} (i : Nat) (effect : String)
    (saved : SavedFrames s.state.effect_arena s.state.call_stack) :
    SavedFrames (afterAdd s i effect).state.effect_arena s.state.call_stack :=
  saved.transport (by simp [afterAdd, Quint.List.replaceAt]) (addKeeps s i effect)

theorem SavedFrames.raise {arena stack} (saved : SavedFrames arena stack) (frame : CallFrame)
    (resting : Resting frame.saved_phase) (entered : Entered frame.saved_phase)
    (context : SavedContext arena frame) : SavedFrames arena (stack ++ [frame]) := by
  intro f member
  rcases List.mem_append.mp member with old | new
  · exact saved f old
  · rw [List.mem_singleton.mp new]; exact ⟨⟨resting, entered⟩, context⟩

end TraceRefinement
