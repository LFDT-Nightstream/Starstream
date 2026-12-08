import EffectActions

open signer_probe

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

theorem LocalScopes.allocate {s : SpecState} (id : Int)
    (path : LocalScopes s.state.effect_arena s.state.effect_head s.state.effect_local_depth) :
    LocalScopes (afterPush s id).state.effect_arena (afterPush s id).state.effect_head
      (afterPush s id).state.effect_local_depth := by
  apply LocalScopes.push (head := s.state.effect_arena.length) (scope := {
    parent := s.state.effect_head, owner := s.state.curr, frame_id := id, effects := Quint.Set.ofList [] })
  · simp [afterPush]
  · apply path.transport
    intro i node hi
    have lt := (List.getElem?_eq_some_iff.mp hi).choose
    exact ⟨node, by simpa [afterPush, List.getElem?_append_left lt] using hi, rfl⟩

theorem LocalScopes.register {s : SpecState} (i : Nat) (effect : String)
    (path : LocalScopes s.state.effect_arena s.state.effect_head s.state.effect_local_depth) :
    LocalScopes (afterAdd s i effect).state.effect_arena s.state.effect_head s.state.effect_local_depth := by
  apply path.transport
  intro j node lookup
  by_cases same : j = i
  · subst j
    have lt := (List.getElem?_eq_some_iff.mp lookup).choose
    have old : Quint.List.nth s.state.effect_arena (i : Int) = node := by
      simp [Quint.List.nth, List.getD, lookup, show ¬(i : Int) < 0 by omega]
    exact ⟨{node with effects := «utils::insert» node.effects effect},
      by simp [afterAdd, Quint.List.replaceAt, lt, old], rfl⟩
  · exact ⟨node, by simpa [afterAdd, Quint.List.replaceAt, List.getElem?_set, same, Ne.symm same] using lookup, rfl⟩

end TraceRefinement
