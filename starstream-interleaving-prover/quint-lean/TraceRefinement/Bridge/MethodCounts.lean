import TraceRefinement.Circuit.MethodMemory
import TraceRefinement.Bridge.Encoding
import TraceRefinement.Spec.Invariant

open StarstreamCircuit CircuitRow ExecutionRows lean_bridge
open ProtogaLattice.Protocols.Memory.MemoryTrace (MemoryState Replay update)

namespace TraceRefinement

/-- ABI counts include duplicate registrations. A readable count agrees with Quint
when present. Future UTXOs rely on zero-initialized RAM until their first registration. -/
def MethodCounts (m : MemoryState) (s : SpecState) : Prop :=
  ∀ i v, m MethodMemory.count [i] = some v →
    (CoroutineId.Utxo i ∈ s.state.abi_method_count → v = Quint.Map.get s.state.abi_method_count (.Utxo i)) ∧
    (s.state.next_utxo_id ≤ i → v = 0)

theorem MethodCounts.keep {op w m f s} {t : SpecState} (counts : MethodCounts m s)
    (other : ¬MethodMemory.changesCount op) (sel : Selected op w) (satisfied : circuit.Sat w)
    (replay : Replay m (circuit.events w) f)
    (same : t.state.abi_method_count = s.state.abi_method_count)
    (next : t.state.next_utxo_id = s.state.next_utxo_id) : MethodCounts f t := by
  unfold MethodCounts
  rw [MethodMemory.stable other sel satisfied replay, same, next]
  exact counts

/-- Loading and construction both allocate a fresh UTXO with an empty ABI. -/
theorem MethodCounts.allocateUtxo {op w m f s} {t : SpecState} (counts : MethodCounts m s)
    (other : ¬MethodMemory.changesCount op) (sel : Selected op w) (satisfied : circuit.Sat w)
    (replay : Replay m (circuit.events w) f)
    (next : t.state.next_utxo_id = s.state.next_utxo_id + 1)
    (init : t.state.abi_method_count = Quint.Map.put s.state.abi_method_count (.Utxo s.state.next_utxo_id) 0) :
    MethodCounts f t := by
  unfold MethodCounts
  rw [next, init]
  intro i v cell
  rw [MethodMemory.stable other sel satisfied replay] at cell
  obtain ⟨known, future⟩ := counts i v cell
  refine ⟨?_, fun h => future (Int.le_trans (Int.le_add_one (Int.le_refl _)) h)⟩
  change CoroutineId.Utxo i ∈ Quint.Map.put s.state.abi_method_count (.Utxo s.state.next_utxo_id) 0 →
    v = Quint.Map.get (Quint.Map.put s.state.abi_method_count (.Utxo s.state.next_utxo_id) 0) (.Utxo i)
  by_cases same : i = s.state.next_utxo_id
  · subst i; simpa using future (Int.le_refl _)
  · simpa [Quint.Map.get_put, same, Ne.symm same] using known

theorem MethodCounts.allocate {minting w m f s} (counts : MethodCounts m s)
    (sel : Selected (constructorCall minting) w) (satisfied : circuit.Sat w)
    (replay : Replay m (circuit.events w) f) (ctor args) :
    MethodCounts f (afterConstructor s minting ctor args) := by
  cases minting
  · exact counts.allocateUtxo (by decide) sel satisfied replay rfl rfl
  · exact counts.keep (by decide) sel satisfied replay rfl rfl

/-- The RAM write and the Quint reset use the same UTXO. -/
theorem MethodCounts.reset {w m f s} (counts : MethodCounts m s)
    (sel : Selected .yieldBegin w) (satisfied : circuit.Sat w) (replay : Replay m (circuit.events w) f)
    (curr : word w (column "COL_CURR_BEFORE") = coroutineCode s.state.curr) :
    (∃ j, s.state.curr = .Utxo j) ∧ MethodCounts f (afterYieldBegin s) := by
  obtain ⟨j, code, write⟩ := MethodMemory.reset sel satisfied replay
  have utxo : s.state.curr = .Utxo j := coroutineCode_injective (curr.symm.trans code)
  refine ⟨⟨j, utxo⟩, ?_⟩
  intro i v cell
  rw [write] at cell
  simp only [afterYieldBegin, utxo]
  by_cases same : i = j
  · subst i; simp [update] at cell; simp [← cell]
  · simp [update, same] at cell
    simpa [Quint.Map.get_put, same, Ne.symm same] using counts i v cell

/-- A checked append to an allocated UTXO has room and leaves future counts zero. -/
theorem MethodCounts.append {op w m f s} {t : SpecState} (counts : MethodCounts m s) (wf : WellFormed s)
    (which : MethodMemory.appends op) (sel : Selected op w) (satisfied : circuit.Sat w)
    (replay : Replay m (circuit.events w) f) {target : CoroutineId}
    (utxo : target = .Utxo (word w MethodMemory.index)) (enabled : target ∈ s.state.enabled_methods)
    (next : t.state.next_utxo_id = s.state.next_utxo_id)
    (updated : t.state.abi_method_count = Quint.Map.setBy s.state.abi_method_count target (· + 1)) :
    Quint.Map.get s.state.abi_method_count target < 255 ∧ MethodCounts f t := by
  obtain ⟨n, read, room, write⟩ := MethodMemory.increment which sel satisfied replay
  obtain ⟨⟨k, same, allocated⟩, present, _registrations⟩ := wf.targets _ enabled
  rw [utxo] at same present
  have indices := CoroutineId.Utxo.inj same
  subst k
  have eq := (counts (word w MethodMemory.index) n read).1 present
  refine ⟨by rw [utxo, ← eq]; exact room, ?_⟩
  intro i v cell
  rw [write] at cell
  rw [updated, next, utxo]
  unfold Quint.Map.setBy
  by_cases same : i = word w MethodMemory.index
  · subst i
    simp [update] at cell
    simp [← cell, eq, Int.not_le.mpr allocated]
  · simp [update, same] at cell
    simpa [Quint.Map.get_put, same, Ne.symm same] using counts i v cell

end TraceRefinement
