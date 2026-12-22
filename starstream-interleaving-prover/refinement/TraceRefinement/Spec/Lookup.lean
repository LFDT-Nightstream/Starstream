import Starstream

/-! Proof notation for looking up values at signed circuit addresses. The executable
specification uses checked lookups. Step proofs supply membership and bounds. -/

open Starstream

namespace Table
variable {α β : Type} [BEq α] [Hashable α] [LawfulBEq α]
def get [Inhabited β] (m : Std.ExtHashMap α β) (k : α) := m.getD k default
def setBy [Inhabited β] (m : Std.ExtHashMap α β) (k : α) (f : β → β) :=
  m.insert k (f (get m k))
@[simp] theorem mem_put (j k : α) (m : Std.ExtHashMap α β) (v : β) :
    j ∈ m.insert k v ↔ j = k ∨ j ∈ m := by rw [Std.ExtHashMap.mem_insert, beq_iff_eq, eq_comm]
variable [Inhabited β] [DecidableEq α]
theorem get_put (m : Std.ExtHashMap α β) (k j : α) (v : β) :
    get (m.insert k v) j = if k = j then v else get m j := by
  simp [get, Std.ExtHashMap.getD_insert]
@[simp] theorem get_put_self (m : Std.ExtHashMap α β) (k : α) (v : β) :
    get (m.insert k v) k = v := by simp [get_put]
@[simp] theorem get_put_of_ne {m : Std.ExtHashMap α β} {k j : α} (v : β) (h : k ≠ j) :
    get (m.insert k v) j = get m j := by simp [get_put, h]
omit [DecidableEq α] in
theorem lookup {m : Std.ExtHashMap α β} {k : α} (h : k ∈ m) : m[k]? = some (get m k) := by
  simp [get, Std.ExtHashMap.getD_eq_getD_getElem?, Std.ExtHashMap.getElem?_eq_some_getElem h]
end Table

namespace Slots
variable {α β : Type}
def length (xs : List α) : Int := xs.length
def indices (xs : List α) := (List.range xs.length).map (fun n : Nat => (n : Int))
@[simp] theorem mem_indices (i : Int) (xs : List α) :
    i ∈ indices xs ↔ 0 ≤ i ∧ i < length xs := by
  simp only [indices, List.mem_map, List.mem_range, length]
  constructor
  · rintro ⟨j, hj, rfl⟩; omega
  · intro h; exact ⟨i.toNat, by omega, by omega⟩
def replaceAt (xs : List α) (i : Int) (x : α) := xs.set i.toNat x
def foldl (xs : List α) (a : β) (f : β → α → β) := xs.foldl f a
def pop (xs : List α) := xs.take (xs.length - 1)
@[simp] theorem length_append (a b : List α) : length (a ++ b) = length a + length b := by simp [length]
variable [Inhabited α]
def nth (xs : List α) (i : Int) := if i < 0 then default else xs.getD i.toNat default
def last (xs : List α) := nth xs (length xs - 1)
theorem nth_eq (xs : List α) (i : Int) :
    nth xs i = if i < 0 then default else (xs[i.toNat]?).getD default := by
  simp [nth, List.getD_eq_getElem?_getD]
theorem nth_mem {xs : List α} {i : Int} (lo : 0 ≤ i) (hi : i < length xs) : nth xs i ∈ xs := by
  unfold length at hi
  rw [nth_eq, ite_eq_right (by omega), List.getElem?_eq_getElem (by omega)]
  exact List.getElem_mem _
theorem nth_append_left {a : List α} (b : List α) {i : Int} (hi : i < length a) :
    nth (a ++ b) i = nth a i := by
  unfold length at hi
  by_cases neg : i < 0
  · simp [nth, neg]
  simp [nth_eq, List.getElem?_append_left (show i.toNat < a.length by omega)]
theorem nth_append_right {a : List α} (b : List α) {i : Int} (hi : length a ≤ i) :
    nth (a ++ b) i = nth b (i - length a) := by
  unfold length at *
  simp [nth_eq, show ¬i < 0 by omega, show ¬i - a.length < 0 by omega,
    List.getElem?_append_right (show a.length ≤ i.toNat by omega),
    show (i - a.length).toNat = i.toNat - a.length by omega]
end Slots

namespace TraceRefinement
abbrev SpecState := Starstream.State
abbrev Allowed (s : SpecState) (op : GuestOp) := guest_allowed s op = true
end TraceRefinement
