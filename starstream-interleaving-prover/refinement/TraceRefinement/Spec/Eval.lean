import TraceRefinement.Spec.Actions
import TraceRefinement.Spec.CallStack

open Starstream

namespace TraceRefinement

theorem guard_bind {α : Type} (p : Prop) [Decidable p] (k : Unit → Option α) (t : α) :
    (guard p >>= k) = some t ↔ p ∧ k () = some t := by
  by_cases h : p <;> simp [guard, h, failure]

theorem last_lookup {α : Type} [Inhabited α] {xs : List α} (h : 0 < xs.length) :
    xs.getLast? = some (Slots.last xs) := by
  rw [List.getLast?_eq_getElem?]
  simp [Slots.last, Slots.length, Slots.nth_eq, show ¬ (xs.length : Int) - 1 < 0 by omega,
    show ((xs.length : Int) - 1).toNat = xs.length - 1 by omega,
    List.getElem?_eq_getElem (show xs.length - 1 < xs.length by omega)]

theorem last_bind {α β : Type} [Inhabited α] (xs : List α) (k : α → Option β) (t : β) :
    (xs.getLast? >>= k) = some t ↔ 0 < xs.length ∧ k (Slots.last xs) = some t := by
  by_cases h : 0 < xs.length
  · rw [last_lookup h]; simp [h]
  · simp [List.eq_nil_of_length_eq_zero (Nat.eq_zero_of_not_pos h)]

theorem map_bind {α β γ : Type} [BEq α] [Hashable α] [LawfulBEq α] [Inhabited β]
    (m : Std.ExtHashMap α β) (a : α) (k : β → Option γ) (t : γ) :
    (m[a]? >>= k) = some t ↔ a ∈ m ∧ k (Table.get m a) = some t := by
  by_cases h : a ∈ m
  · rw [Table.lookup h]; simp [h]
  · simp [h]

theorem pure_some {α : Type} (x y : α) : (pure x : Option α) = some y ↔ x = y := by simp [pure]

theorem map_some {α β : Type} [BEq α] [Hashable α] [LawfulBEq α] [Inhabited β]
    (m : Std.ExtHashMap α β) (a : α) (v : β) :
    m[a]? = some v ↔ a ∈ m ∧ Table.get m a = v := by
  by_cases h : a ∈ m
  · rw [Table.lookup h]; simp [h]
  · simp [h]

theorem lookup_some {α : Type} [Inhabited α] (xs : List α) (i : Int) (v : α) :
    lookup xs i = some v ↔ (0 ≤ i ∧ i < Slots.length xs) ∧ Slots.nth xs i = v := by
  simp only [lookup, guard_bind, Slots.nth_eq, Slots.length]
  by_cases h : 0 ≤ i
  · by_cases hi : i.toNat < xs.length
    · simp [h, show i < (xs.length : Int) by omega, show ¬i < 0 by omega]
    · simp [List.getElem?_eq_none (by omega : xs.length ≤ i.toNat), show ¬i < (xs.length : Int) by omega]
  · simp [h]

theorem lookup_bind {α β : Type} [Inhabited α] (xs : List α) (i : Int) (k : α → Option β) (t : β) :
    (lookup xs i >>= k) = some t ↔ (0 ≤ i ∧ i < Slots.length xs) ∧ k (Slots.nth xs i) = some t := by
  simp [Option.bind_eq_some_iff, lookup_some, and_assoc]

theorem guard_some (p : Prop) [Decidable p] : (guard p : Option Unit) = some () ↔ p := by
  by_cases h : p <;> simp [guard, h, failure]

macro "evalStep" loc:(Lean.Parser.Tactic.location)? : tactic =>
  `(tactic| (
    simp only [Starstream.step, guard_bind, last_bind, map_bind, lookup_bind,
      append_method, check_frame, pop_instance, call_constructor, bind_assoc, pure_bind, pure_some] $[$loc]?
    simp only [action_allowed, execution_finished, Bool.and_eq_true, Bool.or_eq_true, beq_iff_eq,
      decide_eq_true_eq, map_some, lookup_some, and_assoc, Bool.not_eq_true'] $[$loc]?))

end TraceRefinement

namespace TraceRefinement

theorem stackPositive {s op} (h : Allowed s op) : 0 < s.call_stack.length := by
  cases op <;> simp_all [Allowed, guest_allowed, List.length_pos_iff]

theorem returnResult {s : SpecState} {result : List Int} {t}
    (nonempty : 0 < s.call_stack.length) :
    Starstream.step s (.Return result) = some t ↔
      Allowed s .Return ∧ valid_value result = true ∧
      ((Slots.last s.call_stack).kind = .ProgramCall ∨ (Slots.last s.call_stack).kind = .ConstructorCall) ∧
      s.effect_local_depth = 0 ∧
      ((Slots.last s.call_stack).kind = .ConstructorCall ∨ is_token s.curr = true →
        (Slots.last s.call_stack).expected_result = result) ∧
      (is_utxo s.curr = true → s.curr ∈ s.enabled_methods) ∧ afterReturn s result = t := by
  evalStep
  have stack : s.call_stack.set (s.call_stack.length - 1)
      { Slots.last s.call_stack with expected_result := result } =
      s.call_stack.dropLast ++ [{ Slots.last s.call_stack with expected_result := result }] := by
    rw [List.dropLast_eq_take, setLast nonempty]
  have idx : ((s.call_stack.length : Int) - 1).toNat = s.call_stack.length - 1 := by omega
  simp only [nonempty, true_and, afterReturn, Slots.replaceAt, Slots.length, idx, stack, Allowed]
  split_ifs <;> simp_all only [guard_bind, map_bind, pure_some, Std.ExtHashSet.isEmpty_iff,
    Bool.false_eq_true, true_implies, false_implies, true_and, ↓reduceIte]

end TraceRefinement
