import TraceRefinement.Circuit.AbiMemory
import TraceRefinement.Bridge.EffectDictionary
import TraceRefinement.Bridge.MethodCounts

open StarstreamCircuit CircuitRow ExecutionRows lean_bridge
open ProtogaLattice.Protocols.Memory.MemoryTrace (MemoryState Replay update)
open EffectDictionary (slot length)

namespace TraceRefinement

set_option maxRecDepth 8192

/-- Each readable ordinal in the current ABI names the corresponding registration.
A reset shortens the list to zero, so old cells need no clearing. -/
def AbiMethods (len : Int) (m : MemoryState) (s : SpecState) : Prop :=
  ∃ name, EffectDictionary.Dictionary name m len ∧
    ∀ i, CoroutineId.Utxo i ∈ s.state.abi_registrations →
      let methods := Quint.Map.get s.state.abi_registrations (.Utxo i)
      ∀ j, 0 ≤ j → j < Quint.List.length methods →
        ∀ k, m MethodMemory.byOrdinal [i, j] = some k →
          0 ≤ k ∧ k < len ∧ Quint.List.nth methods j = name k

namespace AbiMethods

variable {op : ExecutionRows.Opcode} {w : circuit.Assignment} {m f : MemoryState} {s t : SpecState}

theorem keep (h : AbiMethods (length w) m s) (other : ¬MethodMemory.appends op)
    (sel : Selected op w) (satisfied : circuit.Sat w) (replay : Replay m (circuit.events w) f)
    (same : t.state.abi_registrations = s.state.abi_registrations) :
    AbiMethods (word w (column "COL_METHOD_DICTIONARY_LEN_AFTER")) f t := by
  obtain ⟨name, dict, cells⟩ := h
  rw [EffectDictionary.lengthPreserved satisfied]
  refine ⟨name, EffectDictionary.keep replay dict, ?_⟩
  rw [MethodMemory.ordinalStable other sel satisfied replay, same]
  exact cells

/-- Allocation and YieldBegin both start an empty ABI. -/
theorem clear (h : AbiMethods (length w) m s) (other : ¬MethodMemory.appends op)
    (sel : Selected op w) (satisfied : circuit.Sat w) (replay : Replay m (circuit.events w) f)
    {target} (reset : t.state.abi_registrations = Quint.Map.put s.state.abi_registrations target []) :
    AbiMethods (word w (column "COL_METHOD_DICTIONARY_LEN_AFTER")) f t := by
  obtain ⟨name, dict, cells⟩ := h
  rw [EffectDictionary.lengthPreserved satisfied]
  refine ⟨name, EffectDictionary.keep replay dict, ?_⟩
  rw [MethodMemory.ordinalStable other sel satisfied replay, reset]
  intro i mem
  dsimp only
  by_cases eq : target = .Utxo i
  · rw [eq, Quint.Map.get_put_self]
    intro j lo hi
    exact absurd hi (Int.not_lt.mpr lo)
  rw [Quint.Map.get_put_of_ne _ eq]
  exact cells i (((Quint.Map.mem_put ..).mp mem).resolve_left (Ne.symm eq))

theorem append (h : AbiMethods (length w) m s) (counts : MethodCounts m s) (wf : WellFormed s)
    (which : MethodMemory.appends op) (sel : Selected op w) (satisfied : circuit.Sat w)
    (replay : Replay m (circuit.events w) f) {target : CoroutineId}
    (utxo : target = .Utxo (word w MethodMemory.index)) (enabled : target ∈ s.state.enabled_methods)
    (updated : t.state.abi_registrations = Quint.Map.setBy s.state.abi_registrations target
      (· ++ [Operands.eventIdentity w])) :
    AbiMethods (word w (column "COL_METHOD_DICTIONARY_LEN_AFTER")) f t := by
  obtain ⟨name, dict, cells⟩ := h
  have on := MethodMemory.lookup (Or.inl which) sel satisfied
  have decoded := EffectDictionary.nameOfRow replay dict satisfied on
  have bound := EffectDictionary.slotBound satisfied on
  have read := (MethodMemory.countWrite (.inr which) sel satisfied replay).1
  obtain ⟨present, registered⟩ := (wf.targets _ enabled).2
  rw [utxo] at present registered updated
  have size := ((counts _ _ read).1 present).trans (wf.abi.lengths _ present)
  have write := MethodMemory.ordinalWrite which sel satisfied replay
  rw [size] at write
  rw [EffectDictionary.lengthPreserved satisfied]
  refine ⟨name, EffectDictionary.keep replay dict, ?_⟩
  rw [updated, write]
  unfold Quint.Map.setBy
  intro i mem
  dsimp only
  by_cases same : i = word w MethodMemory.index
  · subst i
    rw [Quint.Map.get_put_self]
    intro j lo hi k cell
    let methods := Quint.Map.get s.state.abi_registrations (.Utxo (word w MethodMemory.index))
    by_cases old : j < Quint.List.length methods
    · rw [Quint.List.nth_append_left _ old]
      apply cells _ registered j lo old k
      simpa [update, methods, show j ≠ Quint.List.length methods from Int.ne_of_lt old] using cell
    · change j < Quint.List.length (methods ++ [Operands.eventIdentity w]) at hi
      rw [Quint.List.length_append] at hi
      have eq : j = Quint.List.length methods := by
        change j < Quint.List.length methods + 1 at hi
        omega
      subst j
      simp [update, methods] at cell
      subst k
      refine ⟨bound.1, bound.2, ?_⟩
      rw [Quint.List.nth_append_right _ (Int.le_refl _), Int.sub_self]
      exact decoded.symm
  · have ne : CoroutineId.Utxo (word w MethodMemory.index) ≠ .Utxo i := by simp [Ne.symm same]
    rw [Quint.Map.get_put_of_ne _ ne]
    intro j lo hi k cell
    exact cells i (((Quint.Map.mem_put ..).mp mem).resolve_left (Ne.symm ne)) j lo hi k
      (by simpa [update, same] using cell)

theorem read (h : AbiMethods (length w) m s) (sel : Selected .readAbi w)
    (satisfied : circuit.Sat w) (replay : Replay m (circuit.events w) f)
    (cursor : word w OutputRows.cursor = s.state.output_cursor)
    (ordinal : word w OutputRows.ordinal = s.state.abi_read_ordinal)
    (present : CoroutineId.Utxo (s.state.output_cursor - 1) ∈ s.state.abi_registrations)
    (lo : 0 ≤ s.state.abi_read_ordinal)
    (hi : s.state.abi_read_ordinal < Quint.List.length
      (Quint.Map.get s.state.abi_registrations (.Utxo (s.state.output_cursor - 1)))) :
    Quint.List.nth (Quint.Map.get s.state.abi_registrations (.Utxo (s.state.output_cursor - 1)))
      s.state.abi_read_ordinal = Operands.eventIdentity w := by
  obtain ⟨name, dict, cells⟩ := h
  have cell := MethodMemory.readOrdinal sel satisfied replay
  rw [cursor, ordinal] at cell
  exact (cells _ present _ lo hi _ cell).2.2.trans
    (EffectDictionary.nameOfRow replay dict satisfied (MethodMemory.readLookup sel satisfied))

end AbiMethods
end TraceRefinement
