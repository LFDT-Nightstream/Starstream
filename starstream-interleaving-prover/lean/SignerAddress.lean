import RangeRows

open PGLApplication ProtogaLattice ProtogaLattice.Exec.Circuit
open StarstreamCircuit

open RangeRows

namespace SignerAddress

private def index := (circuit.column? "COL_METHOD_INDEX").get!
private def selector := (circuit.column? "COL_SEL_ASSERT_SIGNED_BY").get!
private def addr (i : Nat) := (circuit.column? "COL_SIGNER_KEY_ADDR" i).get!

/-- The method-index advice doubles as the signer slot on a signer row. -/
theorem index_bound (w : circuit.Assignment) (sat : circuit.Sat w) :
    (circuit.env w index).val < 2^29 := by
  let terms := termsFor rows68 "COL_METHOD_INDEX" index
  apply bounded w sat index 29 terms (fromChunk _ rfl 68 (chunk := rows68) rfl (by decide))
  · have hs : ∀ t ∈ terms, bitRow t.1 ∈ rows67.map TaggedRow.row ∨
        bitRow t.1 ∈ rows68.map TaggedRow.row := by decide
    exact fun t ht => (hs t ht).elim (fromChunk _ rfl 67 rfl) (fromChunk _ rfl 68 rfl)
  · decide

private def addressRow (i : Nat) : Row Params.v1Modulus :=
  ⟨varLC selector, lc [(index, 2), (one, Fin.ofNat Params.v1Modulus i)], varLC (addr i), 0⟩

/-- The exported address rows: `selector * (2 * index + i) = address i`. -/
theorem addressRows (w : circuit.Assignment) (sat : circuit.Sat w) (i : Fin 2) :
    (⟨varLC ((circuit.column? "COL_SEL_ASSERT_SIGNED_BY").get!),
      lc [((circuit.column? "COL_METHOD_INDEX").get!, 2), (one, Fin.ofNat Params.v1Modulus i.val)],
      varLC ((circuit.column? "COL_SIGNER_KEY_ADDR" i.val).get!), 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) := by
  have mem : ∀ j : Fin 2, addressRow j.val ∈ rows2.map TaggedRow.row := by decide
  exact sat.2 _ (fromChunk _ rfl 2 rfl (mem i))

/-- Each column of the exported implied signer-address family fits in 32 bits
on every satisfying assignment, including rows with an inactive lookup. -/
theorem implied (w : circuit.Assignment) (sat : circuit.Sat w)
    (i column : Nat) (lookup : circuit.column? "COL_SIGNER_KEY_ADDR" i = some column) :
    (circuit.env w column).val < 2^32 := by
  have family : (circuit.families.find? (fun f => f.name == "COL_SIGNER_KEY_ADDR")).map
      (fun f => (f.count, f.width)) = some (2, .implied 32) := by decide
  obtain ⟨f, hf⟩ := Option.map_eq_some_iff.mp family
  simp [Description.column?, hf.1] at lookup
  have count := congrArg Prod.fst hf.2
  change f.count = 2 at count
  have hi : i < 2 := by grind
  have col : column = addr i := by
    simp [addr, Description.column?, hf.1, show i < f.count by omega] at lookup ⊢
    exact lookup.symm
  rw [col]
  have eq : (addressRow i).Holds (circuit.env w) := addressRows w sat ⟨i, hi⟩
  have hone : circuit.env w one = 1 := sat.1
  simp [Row.holds_bilinear, addressRow, varLC, lc, Lin.eval, hone] at eq
  have active := bit_of_row w sat selector (fromChunk _ rfl 49 (chunk := rows49) rfl (by decide))
  have bound := index_bound w sat
  rw [← eq]
  rcases active with h | h <;> simp [h]
  simp only [Fin.val_add, Fin.val_mul]
  have two : (2 : F).val = 2 := rfl
  rw [two]
  change (2 * _ % Params.v1Modulus + i % Params.v1Modulus) % Params.v1Modulus < _
  apply Nat.lt_of_le_of_lt (Nat.mod_le _ _)
  have := Nat.mod_le (2 * (circuit.env w index).val) Params.v1Modulus
  have := Nat.mod_le i Params.v1Modulus
  omega

end SignerAddress
