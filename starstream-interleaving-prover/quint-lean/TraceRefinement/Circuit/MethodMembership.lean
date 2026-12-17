import TraceRefinement.Circuit.MethodMemory
import TraceRefinement.Circuit.ResourceMemory

open StarstreamCircuit CircuitRow RangeRows PGLApplication ExecutionRows
open ProtogaLattice ProtogaLattice.Exec.Circuit
open ProtogaLattice.Protocols.Memory.MemoryTrace

namespace MethodMemory

set_option maxRecDepth 8192
set_option maxHeartbeats 1500000

private def gen := column "COL_ABI_GENERATION_BEFORE"
private def nextGen := column "COL_ABI_GENERATION_AFTER"
private def readGen := column "COL_ABI_GENERATION_READ"
private def version := column "COL_MEMBERSHIP_VERSION"
private def slot := column "COL_METHOD_INDEX"
private def appendGate := column "COL_METHOD_APPEND"
private def present := column "COL_METHOD_PRESENT"
private def inverse := column "COL_MEMBERSHIP_DIFF_INVERSE"
private def constant (v : F) : Lin Params.v1Modulus := ⟨v, []⟩

/-- Boolean result recorded in the method query event. -/
def result (w : circuit.Assignment) := decide (word w present = 1)

private theorem genBound {w} (sat : circuit.Sat w) : (circuit.env w gen).val < 2^32 := by
  let ts := termsFor rows75 "COL_ABI_GENERATION_BEFORE" gen
  apply bounded w sat gen 32 ts (fromChunk _ rfl 75 (chunk := rows75) rfl (by decide))
  · exact fun t ht => fromChunk _ rfl 75 rfl
      ((by decide : ∀ t ∈ ts, bitRow t.1 ∈ rows75.map TaggedRow.row) t ht)
  · decide

theorem lookup {op w} (which : appends op ∨ op = .hasMethod ∨ op = .callMethod)
    (sel : Selected op w) (sat : circuit.Sat w) : circuit.env w (column "COL_METHOD_LOOKUP") = 1 := by
  apply fixedValue
  have h : (⟨⟨-1, [(column "COL_METHOD_LOOKUP",1)]⟩, constant 1, constant 0, 0⟩ :
      Row Params.v1Modulus).Holds (circuit.env w) := by
    rcases which with (rfl | rfl) | rfl | rfl <;> exact exported sel sat 1 rows1
  rw [Row.holds_bilinear] at h ⊢; exact (mul_comm _ _).trans h

private theorem appendEq {op w} (sel : Selected op w) (sat : circuit.Sat w) :
    circuit.env w appendGate = if appends op then 1 else 0 := by
  let v : F := if appends op then 1 else 0
  have h : (⟨⟨v, [(appendGate,-1)]⟩, constant 1, constant 0, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) := by
    cases op <;> exact exported sel sat 0 rows0
  apply Eq.symm
  apply sub_eq_zero.mp
  simpa [Row.holds_bilinear, constant, Lin.eval, sub_eq_add_neg, v] using h

theorem generationStable {op w m f} (other : op ≠ .yieldBegin) (sel : Selected op w)
    (replay : Replay m (circuit.events w) f) : f generation = m generation :=
  (EffectPorts.noWrite replay generation Opcode.yieldBegin.selector
    (EffectPorts.off sel (Ne.symm other)) (by decide)).1

theorem membershipStable {op w m f} (other : ¬appends op) (sel : Selected op w)
    (sat : circuit.Sat w) (replay : Replay m (circuit.events w) f) : f membership = m membership := by
  apply (EffectPorts.noWrite replay membership appendGate _ (by decide)).1
  change ((circuit.env w appendGate).val : Int) = 0
  rw [appendEq sel sat, ite_eq_right other]; rfl

private theorem generationRead {op w m f} (which : appends op ∨ op = .hasMethod ∨ op = .callMethod)
    (sel : Selected op w) (sat : circuit.Sat w) (replay : Replay m (circuit.events w) f) :
    m generation [word w index] = some (word w gen) := by
  have h : (⟨⟨-1, [(readGen,1)]⟩, constant 1, constant 0, 0⟩ :
      Row Params.v1Modulus).Holds (circuit.env w) := by
    rcases which with (rfl | rfl) | rfl | rfl <;> exact exported sel sat 1 rows1
  have on : circuit.env w readGen = 1 := fixedValue _ _ (by rw [Row.holds_bilinear] at h ⊢; exact (mul_comm _ _).trans h)
  have off := EffectPorts.off (other := .yieldBegin) sel (by rcases which with (rfl | rfl) | rfl | rfl <;> decide)
  exact (EffectPorts.noWrite replay generation _ off (by decide)).2 _ _
    (EffectPorts.readEvent (cs := [index]) (v := gen) (g := readGen) (by decide)
      (congrArg (fun x : F => (x.val : Int)) on))

/-- A yield increments the generation with a checked read of its previous value. -/
theorem advanceGeneration {w m f} (sel : Selected .yieldBegin w) (sat : circuit.Sat w)
    (replay : Replay m (circuit.events w) f) :
    ∃ g, m generation [word w index] = some g ∧
      f generation = update m generation [word w index] (g+1) generation := by
  obtain ⟨read, write⟩ := EffectPorts.checkedWrite (id := generation) (cs := [index])
    (v := nextGen) (prior := some gen) replay [] (by simp) (by decide) (by decide) (EffectPorts.on sel)
  have inc : word w nextGen = word w gen + 1 := incWord (genBound sat) (incEq (exported sel sat 2 rows2))
  rw [inc] at write
  exact ⟨_, read, write⟩

private def difference : Lin Params.v1Modulus := ⟨1, [(gen,1),(version,-1)]⟩

private theorem versionEq {w} (sat : circuit.Sat w) :
    difference.eval (circuit.env w) = 0 ↔ word w version = word w gen + 1 := by
  constructor
  · intro h
    apply incWord (genBound sat)
    apply Eq.symm
    apply sub_eq_zero.mp
    simpa [difference, Lin.eval, sub_eq_add_neg, add_comm, add_left_comm, add_assoc] using h
  · intro h
    have eq : circuit.env w version = circuit.env w gen + 1 := by
      apply Fin.ext
      have bound := genBound sat
      simp only [Fin.val_add, show (1 : F).val = 1 by rfl]
      unfold word at h
      unfold Params.v1Modulus
      omega
    simp [difference, Lin.eval, eq, add_comm, add_left_comm]

/-- Registration stamps the selected dictionary slot with generation plus one. -/
theorem stamp {op w m f} (which : appends op) (sel : Selected op w) (sat : circuit.Sat w)
    (replay : Replay m (circuit.events w) f) :
    ∃ g, m generation [word w index] = some g ∧
      f membership = update m membership [word w index, word w slot] (g+1) membership := by
  have on : circuit.env w appendGate = 1 := (appendEq sel sat).trans (ite_eq_left which)
  have h : (⟨varLC appendGate, difference, constant 0, 0⟩ :
      Row Params.v1Modulus).Holds (circuit.env w) := by
    rcases which with rfl | rfl <;> exact exported sel sat 3 rows3
  have eq := (versionEq sat).mp (by simpa [Row.holds_bilinear, varLC, lc, constant, Lin.eval, on] using h)
  have write := (EffectPorts.checkedWrite (id := membership) (cs := [index,slot])
    (v := version) (prior := none) (g := appendGate) replay [] (by simp) (by decide) (by decide)
    (congrArg (fun x : F => (x.val : Int)) on)).2
  rw [eq] at write
  exact ⟨_, generationRead (Or.inl which) sel sat replay, write⟩

/-- A query reports whether the stamp is current. A call requires a current stamp. -/
theorem query {op w m f} (which : op = .hasMethod ∨ op = .callMethod)
    (sel : Selected op w) (sat : circuit.Sat w) (replay : Replay m (circuit.events w) f) :
    ∃ g v, m generation [word w index] = some g ∧ m membership [word w index, word w slot] = some v ∧
      (op = .callMethod ∨ result w = true ↔ v = g+1) := by
  have off : circuit.memoryWitness w appendGate = 0 := by
    change ((circuit.env w appendGate).val : Int) = 0
    rw [appendEq sel sat, ite_eq_right (by rcases which with rfl | rfl <;> decide)]; rfl
  have port : EffectPorts.hasRead membership [index,slot] version op.selector = true := by
    rcases which with rfl | rfl <;> decide
  have read := (EffectPorts.noWrite replay membership appendGate off (by decide)).2 _ _
    (EffectPorts.readEvent port (EffectPorts.on sel))
  refine ⟨_, _, generationRead (Or.inr which) sel sat replay, read, ?_⟩
  rcases which with rfl | rfl
  case inr =>
    have gate : (⟨constant 1, difference, constant 0, 0⟩ :
        Row Params.v1Modulus).Holds (circuit.env w) := exported sel sat 3 rows3
    exact iff_of_true (Or.inl rfl) ((versionEq sat).mp (by
      simpa [Row.holds_bilinear, constant, Lin.eval] using gate))
  rw [or_iff_right (by decide : Opcode.hasMethod ≠ .callMethod)]
  have zero : (⟨difference, varLC present, constant 0, 0⟩ :
      Row Params.v1Modulus).Holds (circuit.env w) := exported sel sat 3 rows3
  have inv : (⟨difference, varLC inverse, ⟨1, [(present,-1)]⟩, 0⟩ :
      Row Params.v1Modulus).Holds (circuit.env w) := exported sel sat 3 rows3
  simp [Row.holds_bilinear, varLC, lc, constant, Lin.eval] at zero inv
  rw [← versionEq sat, result, decide_eq_true_eq]
  constructor
  · intro yes
    have one : circuit.env w present = 1 := Fin.ext (Int.ofNat_inj.mp yes)
    simpa [one, Lin.eval] using zero
  · intro eq
    simp only [Lin.eval] at eq
    rw [eq] at inv
    have one : circuit.env w present = 1 := by
      apply Eq.symm
      apply sub_eq_zero.mp
      simpa [sub_eq_add_neg] using inv.symm
    unfold word; rw [one]; rfl

/-- A method call transfers to the same instance that the resolver returned. -/
theorem callTarget {w} (sel : Selected .callMethod w) (sat : circuit.Sat w) :
    word w ResourceRows.value = word w ResourceRows.callTarget :=
  wordEq _ _ (exported sel sat 3 rows3)

theorem resolved {op w} (which : op = .hasMethod ∨ op = .callMethod)
    (sel : Selected op w) (sat : circuit.Sat w) :
    word w ResourceRows.holder = word w (column "COL_CURR_BEFORE") ∧
    word w ResourceRows.value = 4 * word w index + 1 := by
  rcases which with rfl | rfl
  · exact ⟨wordEq _ _ (exported sel sat 3 rows3), utxoIndex sat _ (exported sel sat 3 rows3)⟩
  · exact ⟨wordEq _ _ (exported sel sat 3 rows3),
      (callTarget sel sat).trans (utxoIndex sat _ (exported sel sat 3 rows3))⟩

end MethodMemory
