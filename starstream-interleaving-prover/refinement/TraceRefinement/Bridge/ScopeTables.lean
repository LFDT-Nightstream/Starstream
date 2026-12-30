import TraceRefinement.Spec.Actions
import TraceRefinement.Circuit.EffectPorts
import TraceRefinement.Bridge.Encoding

open Starstream ProtogaLattice.Protocols.Memory.MemoryTrace

namespace TraceRefinement

/-- Registration is false beyond the current end of the append-only arena. -/
def registeredAt (arena : List EffectScope) (i : Nat) (effect : EventIdentity) : Prop :=
  ∃ node : EffectScope, arena[i]? = some node ∧ effect ∈ node.effects

structure ScopeTables (name : Int → EventIdentity) (len : Int)
    (m : MemoryState) (arena : List EffectScope) : Prop where
  metadata : ∀ (i : Nat) (node : EffectScope), arena[i]? = some node →
    (∀ v, m ScopeMemory.owner [i+1] = some v → v = coroutineCode node.owner) ∧
    (∀ v, m ScopeMemory.frameId [i+1] = some v → v = node.frame_id)
  registration : ∀ (i : Nat) (slot v : Int), 0 ≤ slot → slot < len → m ScopeMemory.registered [i+1,slot] = some v →
    (v = 1 ↔ registeredAt arena i (name slot))

theorem ScopeTables.keep {name len m arena} (rep : ScopeTables name len m arena) {f : MemoryState}
    (owners : f ScopeMemory.owner = m ScopeMemory.owner) (ids : f ScopeMemory.frameId = m ScopeMemory.frameId) (regs : f ScopeMemory.registered = m ScopeMemory.registered) : ScopeTables name len f arena := by
  constructor
  · rw [owners, ids]; exact rep.metadata
  · rw [regs]; exact rep.registration

private theorem insertEffects (s : Std.ExtHashSet EventIdentity) (e x : EventIdentity) :
    x ∈ Std.ExtHashSet.insert s e ↔ x ∈ s ∨ x = e := by
  rw [Std.ExtHashSet.mem_insert, beq_iff_eq, eq_comm, or_comm]

theorem ScopeTables.allocate {name len m f} {s : SpecState} (id : Int)
    (rep : ScopeTables name len m s.effect_arena)
    (owners : ∀ a, f ScopeMemory.owner a = if a = [(s.effect_arena.length : Int)+1] then some (coroutineCode s.curr) else m ScopeMemory.owner a)
    (ids : ∀ a, f ScopeMemory.frameId a = if a = [(s.effect_arena.length : Int)+1] then some id else m ScopeMemory.frameId a)
    (regs : f ScopeMemory.registered = m ScopeMemory.registered) : ScopeTables name len f (afterPush s id).effect_arena := by
  let node : EffectScope := { parent := s.effect_head, owner := s.curr, frame_id := id, effects := (∅ : Std.ExtHashSet _) }
  change ScopeTables name len f (s.effect_arena ++ [node])
  constructor
  · intro i n h
    by_cases ht : i < s.effect_arena.length
    · rw [List.getElem?_append_left ht] at h
      have ne : (i : Int) ≠ (s.effect_arena.length : Int) := by omega
      simpa [owners, ids, ne] using rep.metadata i n h
    · rw [List.getElem?_append_right (by omega)] at h
      obtain ⟨eq, rfl⟩ : i = s.effect_arena.length ∧ n = node := by
        have b := (List.getElem?_eq_some_iff.mp h).choose
        simp at b
        have eq : i = s.effect_arena.length := by omega
        simpa [eq] using And.intro eq (Option.some.inj (by simpa [eq] using h) |>.symm)
      simp [owners, ids, node, eq]
  · intro i k v lo hi read
    rw [regs] at read
    rw [rep.registration i k v lo hi read]
    unfold registeredAt
    by_cases lt : i < s.effect_arena.length
    · rw [List.getElem?_append_left lt]
    · rw [List.getElem?_eq_none (by omega : s.effect_arena.length ≤ i),
          List.getElem?_append_right (by omega)]
      cases i - s.effect_arena.length <;> simp [node]

theorem ScopeTables.register {name len m f} {s : SpecState} (i : Nat) (k : Int)
    (lt : i < s.effect_arena.length) (rep : ScopeTables name len m s.effect_arena)
    (inRange : 0 ≤ k ∧ k < len)
    (unique : ∀ a b : Int, 0 ≤ a → a < len → 0 ≤ b → b < len → name a = name b → a = b)
    (owners : f ScopeMemory.owner = m ScopeMemory.owner) (ids : f ScopeMemory.frameId = m ScopeMemory.frameId)
    (regs : ∀ a, f ScopeMemory.registered a = if a = [(i : Int)+1,k] then some 1 else m ScopeMemory.registered a) :
    ScopeTables name len f (afterAdd s i (name k)).effect_arena := by
  let old := s.effect_arena[i]
  let node : EffectScope := { old with effects := Std.ExtHashSet.insert old.effects (name k) }
  have atI : s.effect_arena[i]? = some old := List.getElem?_eq_getElem lt
  have nth : Slots.nth s.effect_arena (i : Int) = old := by
    simp [Slots.nth, List.getD_eq_getElem?_getD, atI, show ¬(i : Int) < 0 by omega]
  change ScopeTables name len f (s.effect_arena.set (i : Int).toNat _)
  simp only [Int.toNat_natCast, nth]
  change ScopeTables name len f (s.effect_arena.set i node)
  constructor
  · intro j n hj
    rw [owners, ids]
    by_cases eq : i = j
    · subst j; simp [lt] at hj
      subst n; exact rep.metadata i old atI
    · exact rep.metadata j n (by rwa [List.getElem?_set_ne eq] at hj)
  · intro j slot v lo hi read
    rw [regs] at read
    by_cases eq : i = j
    · subst j
      by_cases same : slot = k
      · subst slot
        simp at read
        subst v
        simp [registeredAt, lt, node]
      · have ne : name slot ≠ name k := fun he => same (unique _ _ lo hi inRange.1 inRange.2 he)
        simp [same] at read
        simpa [registeredAt, lt, atI, node, insertEffects, ne, Ne.symm ne, old] using rep.registration i slot v lo hi read
    · have ne : (j : Int) ≠ (i : Int) := by omega
      simp [ne] at read
      simpa [registeredAt, List.getElem?_set_ne eq] using rep.registration j slot v lo hi read

end TraceRefinement
