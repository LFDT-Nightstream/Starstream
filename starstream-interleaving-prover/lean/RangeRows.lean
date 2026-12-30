import StarstreamCircuit

open PGLApplication ProtogaLattice ProtogaLattice.Exec.Circuit
open StarstreamCircuit

deriving instance DecidableEq for ProtogaLattice.Exec.Circuit.Lin, ProtogaLattice.Exec.Circuit.Row

namespace RangeRows

def rows := circuit.constraints.map TaggedRow.row

-- Chunk numbers are search hints. Lean checks the chunk against the circuit
-- and each requested row against the chunk.
theorem fromChunk {r : Row Params.v1Modulus} {chunk : List TaggedRow}
    (chunks : List (List TaggedRow)) (flattened : chunks.flatten = circuit.constraints)
    (n : Nat) (atIndex : chunks[n]? = some chunk) (member : r ∈ chunk.map TaggedRow.row) :
    r ∈ rows := by
  obtain ⟨tag, htag, rfl⟩ := List.mem_map.mp member
  apply List.mem_map_of_mem
  rw [← flattened]
  exact List.mem_flatten.mpr ⟨chunk, List.mem_of_getElem? atIndex, htag⟩

def lc (terms : List (Nat × F)) : Lin Params.v1Modulus := ⟨0, terms⟩
def varLC (c : Nat) := lc [(c, 1)]
def one := circuit.oneColumn
def bitRow (c : Nat) : Row Params.v1Modulus :=
  ⟨varLC c, lc [(c, 1), (one, -1)], lc [], 0⟩

theorem bit_of_row (w : circuit.Assignment) (sat : circuit.Sat w) (c : Nat)
    (h : bitRow c ∈ rows) : circuit.env w c = 0 ∨ circuit.env w c = 1 := by
  have eq := sat.2 _ h
  have hone : circuit.env w one = 1 := sat.1
  change (bitRow c).Holds _ at eq
  simp [Row.holds_bilinear, bitRow, varLC, lc, Lin.eval, hone, ← sub_eq_add_neg] at eq
  let : Fact (Nat.Prime Params.v1Modulus) := ⟨Params.v1_prime⟩
  have split (x : ZMod Params.v1Modulus) (hx : x * (x - 1) = 0) : x = 0 ∨ x = 1 := by
    rwa [mul_eq_zero, sub_eq_zero] at hx
  exact split _ eq

theorem sum_bound (env : Nat → F) (ts : List (Nat × F))
    (bits : ∀ t ∈ ts, env t.1 = 0 ∨ env t.1 = 1) :
    ((ts.map fun t => t.2 * env t.1).sum : F).val ≤ (ts.map fun t => t.2.val).sum := by
  induction ts with
  | nil => simp
  | cons t ts ih =>
    have tail := ih (fun x hx => bits x (List.mem_cons_of_mem _ hx))
    simp only [List.map_cons, List.sum_cons, Fin.val_add]
    apply (Nat.mod_le _ _).trans
    apply Nat.add_le_add _ tail
    rcases bits t List.mem_cons_self with h | h <;> simp [h]

def termsFor (chunk : List TaggedRow) (name : String) (column : Nat) :=
  ((chunk.find? fun r => r.label == name && r.row.c == varLC column).map
    (fun r => r.row.a.terms)).get!

theorem bounded (w : circuit.Assignment) (sat : circuit.Sat w) (column bits : Nat)
    (terms : List (Nat × F)) (mem : (⟨lc terms, varLC one, varLC column, 0⟩ : Row Params.v1Modulus) ∈ rows)
    (inputs : ∀ t ∈ terms, bitRow t.1 ∈ rows) (weight : (terms.map fun t => t.2.val).sum < 2^bits) :
    (circuit.env w column).val < 2^bits := by
  have eq := sat.2 _ mem
  have hone : circuit.env w one = 1 := sat.1
  simp [Row.holds_bilinear, lc, varLC, Lin.eval, hone] at eq
  rw [← eq]
  exact (sum_bound _ terms fun t ht => bit_of_row w sat _ (inputs t ht)).trans_lt weight

end RangeRows
