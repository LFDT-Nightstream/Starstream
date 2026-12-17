import TraceRefinement.Circuit.EffectPorts

/-! The current ABI registration count is addressed by the UTXO index without its tag. -/

open StarstreamCircuit CircuitRow RangeRows PGLApplication ExecutionRows
open ProtogaLattice ProtogaLattice.Exec.Circuit
open ProtogaLattice.Protocols.Memory.MemoryTrace

namespace MethodMemory

set_option maxRecDepth 8192
set_option maxHeartbeats 1500000

def index := column "COL_ABI_UTXO_INDEX"
private def addr := column "COL_ABI_METHOD_COUNT_ADDR"
private def before := column "COL_ABI_METHOD_COUNT_BEFORE"
private def after := column "COL_ABI_METHOD_COUNT_AFTER"
private def write := column "COL_ABI_METHOD_COUNT_WRITE"
private def k (v : F) : Lin Params.v1Modulus := ⟨v, []⟩

private theorem indexBound {w} (sat : circuit.Sat w) : (circuit.env w index).val < 2^32 := by
  let ts := termsFor rows75 "COL_ABI_UTXO_INDEX" index
  apply bounded w sat index 32 ts (fromChunk _ rfl 75 (chunk := rows75) rfl (by decide))
  · have bits : ∀ t ∈ ts, bitRow t.1 ∈ rows74.map TaggedRow.row ∨ bitRow t.1 ∈ rows75.map TaggedRow.row := by decide
    intro t ht
    rcases bits t ht with h | h
    · exact fromChunk _ rfl 74 rfl h
    · exact fromChunk _ rfl 75 rfl h
  · decide

/-- The supported operations that change the ABI count. -/
def changesCount (op : Opcode) := op = .yieldBegin ∨ op = .registerMethod
instance (op : Opcode) : Decidable (changesCount op) := by unfold changesCount; infer_instance

/-- Both the current coroutine and a resolved target use the same packed UTXO encoding. -/
theorem utxoIndex {w} (sat : circuit.Sat w) (cid : Nat)
    (h : (⟨k 1, ⟨-1, [(cid,1),(index,-4)]⟩, k 0, 0⟩ :
      Row Params.v1Modulus).Holds (circuit.env w)) :
    word w cid = 4 * word w index + 1 := by
  simp [Row.holds_bilinear, k, Lin.eval] at h
  have eqn : circuit.env w cid = 4 * circuit.env w index + 1 :=
    solveTarget _ _ 1 h
  have bound := indexBound sat
  unfold word
  rw [eqn]
  simp only [Fin.val_add, Fin.val_mul]
  change ((((4 * _) % Params.v1Modulus + 1) % Params.v1Modulus : Nat) : Int) = _
  unfold Params.v1Modulus
  omega

/-- The same constraint identifies the running UTXO and the index of its ABI. -/
theorem currentUtxo {op w} (which : changesCount op) (sel : Selected op w) (sat : circuit.Sat w) :
    word w (column "COL_CURR_BEFORE") = 4 * word w index + 1 := by
  apply utxoIndex sat
  rcases which with rfl | rfl <;> exact exported sel sat 2 rows2

private theorem writeGate {op w} (sel : Selected op w) (sat : circuit.Sat w) :
    circuit.env w write = if changesCount op then 1 else 0 := by
  let v : F := if changesCount op then 1 else 0
  have h : (⟨⟨v, [(write,-1)]⟩, k 1, k 0, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) := by
    cases op <;> exact exported sel sat 0 rows0
  apply Eq.symm
  apply sub_eq_zero.mp
  simpa [Row.holds_bilinear, k, Lin.eval, sub_eq_add_neg, v] using h

/-- Outside registration and yield the count table is unchanged. -/
theorem stable {op w m f} (other : ¬changesCount op) (sel : Selected op w) (sat : circuit.Sat w)
    (replay : Replay m (circuit.events w) f) : f count = m count := by
  apply (EffectPorts.noWrite replay count write _ (by decide)).1
  change ((circuit.env w write).val : Int) = 0
  rw [writeGate sel sat, ite_eq_right other]; rfl

private theorem countWrite {op w m f} (which : changesCount op) (sel : Selected op w) (sat : circuit.Sat w)
    (replay : Replay m (circuit.events w) f) :
    m count [word w index] = some (word w before) ∧
    f count = update m count [word w index] (word w after) count := by
  have on : EffectPorts.gate w write := by
    change ((circuit.env w write).val : Int) = 1
    rw [writeGate sel sat, ite_eq_left which]; rfl
  have address : word w addr = word w index := by
    apply wordEq
    rcases which with rfl | rfl <;> exact exported sel sat 1 rows1
  rw [← address]
  exact EffectPorts.checkedWrite (id := count) (cs := [addr]) (v := after)
    (prior := some before) replay [] (by simp) (by decide) (by decide) on

/-- Yield clears exactly the running UTXO's method count. -/
theorem reset {w m f} (sel : Selected .yieldBegin w) (sat : circuit.Sat w)
    (replay : Replay m (circuit.events w) f) :
    ∃ i, word w (column "COL_CURR_BEFORE") = 4 * i + 1 ∧ f count = update m count [i] 0 count := by
  have cell := (countWrite (Or.inl rfl) sel sat replay).2
  have cleared : circuit.env w after = 0 := fixedValue _ _ (exported sel sat 1 rows1)
  rw [show word w after = 0 from congrArg (fun x : F => (x.val : Int)) cleared] at cell
  exact ⟨_, currentUtxo (Or.inl rfl) sel sat, cell⟩

/-- Both counts are bytes. The incoming bound excludes field wrap and the outgoing
bound rules out registering another method when the count is already 255. -/
theorem increment {w m f} (sel : Selected .registerMethod w) (sat : circuit.Sat w)
    (replay : Replay m (circuit.events w) f) :
    ∃ i n, word w (column "COL_CURR_BEFORE") = 4 * i + 1 ∧
      m count [i] = some n ∧ n < 255 ∧ f count = update m count [i] (n + 1) count := by
  have lo : (circuit.env w before).val < 2^8 := by
    let ts := termsFor rows74 "COL_ABI_METHOD_COUNT_BEFORE" before
    apply bounded w sat before 8 ts (fromChunk _ rfl 74 (chunk := rows74) rfl (by decide))
    · exact fun t ht => fromChunk _ rfl 74 rfl
        ((by decide : ∀ t ∈ ts, bitRow t.1 ∈ rows74.map TaggedRow.row) t ht)
    · decide
  have hi : (circuit.env w after).val < 2^8 := by
    let ts := termsFor rows74 "COL_ABI_METHOD_COUNT_AFTER" after
    apply bounded w sat after 8 ts (fromChunk _ rfl 74 (chunk := rows74) rfl (by decide))
    · exact fun t ht => fromChunk _ rfl 74 rfl
        ((by decide : ∀ t ∈ ts, bitRow t.1 ∈ rows74.map TaggedRow.row) t ht)
    · decide
  have inc : word w after = word w before + 1 :=
    incWord (by omega) (incEq (exported sel sat 1 rows1))
  obtain ⟨read, written⟩ := countWrite (Or.inr rfl) sel sat replay
  rw [inc] at written
  refine ⟨_, _, currentUtxo (Or.inr rfl) sel sat, read, ?_, written⟩
  unfold word at inc ⊢
  omega

end MethodMemory
