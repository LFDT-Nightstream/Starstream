import TraceRefinement.Spec.CallStack

open Veil lean_bridge

namespace TraceRefinement

/-- The count measures the ordered list, including duplicate registrations. -/
def AbiLengths (counts : Quint.Map CoroutineId Int) (lists : Quint.Map CoroutineId (List String)) : Prop :=
  ∀ c, c ∈ counts → Quint.Map.get counts c = Quint.List.length (Quint.Map.get lists c)

theorem AbiLengths.put {counts lists c n xs} (h : AbiLengths counts lists)
    (size : n = Quint.List.length xs) :
    AbiLengths (Quint.Map.put counts c n) (Quint.Map.put lists c xs) := by
  intro k mem
  by_cases eq : k = c
  · subst k; simpa using size
  rw [Quint.Map.get_put_of_ne _ (Ne.symm eq), Quint.Map.get_put_of_ne _ (Ne.symm eq)]
  exact h k (((Quint.Map.mem_put ..).mp mem).resolve_left eq)

theorem AbiLengths.append {counts lists c method} (h : AbiLengths counts lists) (present : c ∈ counts) :
    AbiLengths (Quint.Map.setBy counts c (· + 1)) (Quint.Map.setBy lists c (· ++ [method])) := by
  apply h.put
  simp [Quint.List.length, h c present]

/-- Only GetStorage starts an ABI scan. While it is in progress, the last
output exists and the ordinal and remaining reads partition its ABI. -/
structure AbiState (s : SpecState) : Prop where
  lengths : AbiLengths s.state.abi_method_count s.state.abi_registrations
  cursor : 0 ≤ s.state.output_cursor
  pending : 0 < s.state.abi_read_remaining →
    s.state.tx_phase = .Running ∧ s.state.curr = .Coord 0 ∧
    0 < s.state.tx_outputs.length ∧ 0 ≤ s.state.output_cursor - 1 ∧
    s.state.output_cursor - 1 < s.state.next_utxo_id ∧ 0 ≤ s.state.abi_read_ordinal ∧
    s.state.abi_read_ordinal + s.state.abi_read_remaining =
      Quint.Map.get s.state.abi_method_count (.Utxo (s.state.output_cursor - 1))

namespace AbiState

variable {s t : SpecState}

theorem idle (h : AbiState s)
    (off : s.state.tx_phase = .Loading ∨ s.state.curr ≠ .Coord 0)
    (cursor : t.state.output_cursor = s.state.output_cursor)
    (remaining : t.state.abi_read_remaining = s.state.abi_read_remaining)
    (lengths : AbiLengths t.state.abi_method_count t.state.abi_registrations) : AbiState t := by
  refine ⟨lengths, cursor ▸ h.cursor, fun pos => ?_⟩
  obtain ⟨run, root, _⟩ := h.pending (remaining ▸ pos)
  cases (off.resolve_right (fun ne => ne root)).symm.trans run

theorem advance (h : AbiState s) (off : s.state.abi_read_remaining = 0)
    (cursor : t.state.output_cursor = s.state.output_cursor + 1)
    (remaining : t.state.abi_read_remaining = s.state.abi_read_remaining)
    (lengths : AbiLengths t.state.abi_method_count t.state.abi_registrations) : AbiState t :=
  ⟨lengths, by have := h.cursor; omega, fun pos => by omega⟩

theorem start (h : AbiState s) (run : t.state.tx_phase = .Running) (root : t.state.curr = .Coord 0)
    (cursor : t.state.output_cursor = s.state.output_cursor + 1)
    (allocated : s.state.output_cursor < t.state.next_utxo_id)
    (output : 0 < t.state.tx_outputs.length)
    (remaining : t.state.abi_read_remaining = Quint.Map.get t.state.abi_method_count (.Utxo s.state.output_cursor))
    (ordinal : t.state.abi_read_ordinal = 0)
    (lengths : AbiLengths t.state.abi_method_count t.state.abi_registrations) : AbiState t := by
  have lo := h.cursor
  refine ⟨lengths, by omega, fun _ => ⟨run, root, output, by omega, by omega, by omega, ?_⟩⟩
  rw [ordinal, cursor, Int.add_sub_cancel, Int.zero_add, remaining]

theorem read (h : AbiState s) (pos : 0 < s.state.abi_read_remaining)
    (remaining : t.state.abi_read_remaining = s.state.abi_read_remaining - 1)
    (ordinal : t.state.abi_read_ordinal = s.state.abi_read_ordinal + 1)
    (cursor : t.state.output_cursor = s.state.output_cursor)
    (outputs : t.state.tx_outputs.length = s.state.tx_outputs.length)
    (next : t.state.next_utxo_id = s.state.next_utxo_id) (tx : t.state.tx_phase = s.state.tx_phase)
    (curr : t.state.curr = s.state.curr) (counts : t.state.abi_method_count = s.state.abi_method_count)
    (lists : t.state.abi_registrations = s.state.abi_registrations) : AbiState t := by
  obtain ⟨run, root, output, lo, hi, index, size⟩ := h.pending pos
  refine ⟨by rw [counts, lists]; exact h.lengths, cursor ▸ h.cursor, fun _ => ?_⟩
  rw [tx, curr, outputs, cursor, next, counts, ← size]
  exact ⟨run, root, output, lo, hi, by omega, by omega⟩

end AbiState
end TraceRefinement
