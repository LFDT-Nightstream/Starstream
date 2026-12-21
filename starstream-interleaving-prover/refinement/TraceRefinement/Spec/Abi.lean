import TraceRefinement.Spec.CallStack

open Starstream

namespace TraceRefinement

/-- The count measures the ordered list, including duplicate registrations. -/
def AbiLengths (counts : Std.ExtHashMap CoroutineId Int) (lists : Std.ExtHashMap CoroutineId (List EventIdentity)) : Prop :=
  ∀ c, c ∈ counts → Table.get counts c = Slots.length (Table.get lists c)

theorem AbiLengths.put {counts lists c n xs} (h : AbiLengths counts lists)
    (size : n = Slots.length xs) :
    AbiLengths (Std.ExtHashMap.insert counts c n) (Std.ExtHashMap.insert lists c xs) := by
  intro k mem
  by_cases eq : k = c
  · subst k; simpa using size
  rw [Table.get_put_of_ne _ (Ne.symm eq), Table.get_put_of_ne _ (Ne.symm eq)]
  exact h k (((Table.mem_put ..).mp mem).resolve_left eq)

theorem AbiLengths.append {counts lists c method} (h : AbiLengths counts lists) (present : c ∈ counts) :
    AbiLengths (Table.setBy counts c (· + 1)) (Table.setBy lists c (· ++ [method])) := by
  apply h.put
  simp [Slots.length, h c present]

/-- Only GetStorage starts an ABI scan. While it is in progress, the last
output exists and the ordinal and remaining reads partition its ABI. -/
structure AbiState (s : SpecState) : Prop where
  lengths : AbiLengths s.abi_method_count s.abi_registrations
  cursor : 0 ≤ s.output_cursor
  pending : 0 < s.abi_read_remaining →
    s.tx_phase = .Running ∧ s.curr = .Coord 0 ∧
    0 < s.tx_outputs.length ∧ 0 ≤ s.output_cursor - 1 ∧
    s.output_cursor - 1 < s.next_utxo_id ∧ 0 ≤ s.abi_read_ordinal ∧
    s.abi_read_ordinal + s.abi_read_remaining =
      Table.get s.abi_method_count (.Utxo (s.output_cursor - 1))

namespace AbiState

variable {s t : SpecState}

theorem idle (h : AbiState s)
    (off : s.tx_phase = .Loading ∨ s.curr ≠ .Coord 0)
    (cursor : t.output_cursor = s.output_cursor)
    (remaining : t.abi_read_remaining = s.abi_read_remaining)
    (lengths : AbiLengths t.abi_method_count t.abi_registrations) : AbiState t := by
  refine ⟨lengths, cursor ▸ h.cursor, fun pos => ?_⟩
  obtain ⟨run, root, _⟩ := h.pending (remaining ▸ pos)
  cases (off.resolve_right (fun ne => ne root)).symm.trans run

theorem advance (h : AbiState s) (off : s.abi_read_remaining = 0)
    (cursor : t.output_cursor = s.output_cursor + 1)
    (remaining : t.abi_read_remaining = s.abi_read_remaining)
    (lengths : AbiLengths t.abi_method_count t.abi_registrations) : AbiState t :=
  ⟨lengths, by have := h.cursor; omega, fun pos => by omega⟩

theorem start (h : AbiState s) (run : t.tx_phase = .Running) (root : t.curr = .Coord 0)
    (cursor : t.output_cursor = s.output_cursor + 1)
    (allocated : s.output_cursor < t.next_utxo_id)
    (output : 0 < t.tx_outputs.length)
    (remaining : t.abi_read_remaining = Table.get t.abi_method_count (.Utxo s.output_cursor))
    (ordinal : t.abi_read_ordinal = 0)
    (lengths : AbiLengths t.abi_method_count t.abi_registrations) : AbiState t := by
  have lo := h.cursor
  refine ⟨lengths, by omega, fun _ => ⟨run, root, output, by omega, by omega, by omega, ?_⟩⟩
  rw [ordinal, cursor, Int.add_sub_cancel, Int.zero_add, remaining]

theorem read (h : AbiState s) (pos : 0 < s.abi_read_remaining)
    (remaining : t.abi_read_remaining = s.abi_read_remaining - 1)
    (ordinal : t.abi_read_ordinal = s.abi_read_ordinal + 1)
    (cursor : t.output_cursor = s.output_cursor)
    (outputs : t.tx_outputs.length = s.tx_outputs.length)
    (next : t.next_utxo_id = s.next_utxo_id) (tx : t.tx_phase = s.tx_phase)
    (curr : t.curr = s.curr) (counts : t.abi_method_count = s.abi_method_count)
    (lists : t.abi_registrations = s.abi_registrations) : AbiState t := by
  obtain ⟨run, root, output, lo, hi, index, size⟩ := h.pending pos
  refine ⟨by rw [counts, lists]; exact h.lengths, cursor ▸ h.cursor, fun _ => ?_⟩
  rw [tx, curr, outputs, cursor, next, counts, ← size]
  exact ⟨run, root, output, lo, hi, by omega, by omega⟩

end AbiState
end TraceRefinement
