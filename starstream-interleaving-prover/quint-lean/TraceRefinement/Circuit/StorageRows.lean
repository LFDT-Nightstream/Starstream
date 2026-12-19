import TraceRefinement.Circuit.ExecutionRows

open StarstreamCircuit CircuitRow RangeRows PGLApplication ExecutionRows
open ProtogaLattice ProtogaLattice.Exec.Circuit

namespace StorageRows

set_option maxRecDepth 8192
set_option maxHeartbeats 1500000

private def k (v : F) : Lin Params.v1Modulus := ⟨v, []⟩
def utxo := column "COL_UTXO_LOAD"
def token := column "COL_TOKEN_LOAD"
def abiBefore := column "COL_LAST_INPUT_HAS_ABI_BEFORE"
def abiAfter := column "COL_LAST_INPUT_HAS_ABI_AFTER"

theorem preloadAbi {w} (sel : Selected .preloadMethod w) (sat : circuit.Sat w) :
    word w abiAfter = 1 :=
  congrArg (fun x : F => (x.val : Int)) (fixedValue abiAfter 1 (exported sel sat 1 rows1))

/-- The two load bits partition the shared storage selector. -/
theorem kind {w} (sel : Selected .setStorage w) (sat : circuit.Sat w) :
    (circuit.env w utxo = 1 ∧ circuit.env w token = 0) ∨
    (circuit.env w utxo = 0 ∧ circuit.env w token = 1) := by
  have loads : (⟨⟨1, [(token,-1),(utxo,-1)]⟩, k 1, k 0, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) :=
    exported sel sat 1 rows1
  have bit (c : Nat) (h : bitRow c ∈ rows49.map TaggedRow.row) := bit_of_row w sat c (fromChunk _ rfl 49 rfl h)
  rcases bit utxo (by decide) with u | u <;> rcases bit token (by decide) with t | t
  · simp [Row.holds_bilinear, k, Lin.eval, t, u] at loads
    exact absurd loads (by decide)
  · exact .inr ⟨u,t⟩
  · exact .inl ⟨u,t⟩
  · simp [Row.holds_bilinear, k, Lin.eval, t, u] at loads
    exact absurd loads (by decide)

theorem loading {w} (sel : Selected .setStorage w) (sat : circuit.Sat w) :
    word w (column "COL_TX_PHASE_BEFORE") = 0 ∧
    word w (column "COL_TX_PHASE_AFTER") = word w (column "COL_TX_PHASE_BEFORE") ∧
    word w (column "COL_CURR_PHASE_AFTER") = word w (column "COL_CURR_PHASE_BEFORE") ∧
    word w (column "COL_EFFECT_HEAD_AFTER") = word w (column "COL_EFFECT_HEAD_BEFORE") ∧
    word w (column "COL_EFFECT_DEPTH_AFTER") = word w (column "COL_EFFECT_DEPTH_BEFORE") := by
  refine ⟨?_, wordEq _ _ (exported sel sat 0 rows0), wordEq _ _ (exported sel sat 0 rows0),
    wordEq _ _ (exported sel sat 5 rows5), wordEq _ _ (exported sel sat 5 rows5)⟩
  exact congrArg (fun x : F => (x.val : Int))
    (fixedValue (column "COL_TX_PHASE_BEFORE") 0 (exported sel sat 0 rows0))

private theorem gated {w : circuit.Assignment} {c : Nat} {b : Lin Params.v1Modulus}
    (on : circuit.env w c = 1)
    (h : (⟨varLC c, b, k 0, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w)) :
    (⟨k 1, b, k 0, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) := by
  simpa [Row.holds_bilinear, k, varLC, lc, Lin.eval, on] using h

theorem utxoInput {w} (sel : Selected .setStorage w) (sat : circuit.Sat w) (on : circuit.env w utxo = 1) :
    word w (column "COL_NEXT_TOKEN_ID_BEFORE") = 0 ∧ word w abiBefore = 1 ∧ word w abiAfter = 0 := by
  exact ⟨congrArg (fun x : F => (x.val : Int))
      (fixedValue (column "COL_NEXT_TOKEN_ID_BEFORE") 0 (gated on (exported sel sat 0 rows0))),
    congrArg (fun x : F => (x.val : Int)) (fixedValue abiBefore 1 (gated on (exported sel sat 1 rows1))),
    congrArg (fun x : F => (x.val : Int)) (fixedValue abiAfter 0 (gated on (exported sel sat 1 rows1)))⟩

theorem tokenAbi {w} (sel : Selected .setStorage w) (sat : circuit.Sat w) (on : circuit.env w token = 1) :
    word w abiAfter = word w abiBefore :=
  wordEq _ _ (gated on (exported sel sat 1 rows1))

/-- Token types are indexed by the packed ID of the next token. -/
theorem tokenEventOwner {w} (sel : Selected .setStorage w) (sat : circuit.Sat w) (on : circuit.env w token = 1) :
    word w (column "COL_EVENT_OWNER") = 4 * word w (column "COL_NEXT_TOKEN_ID_BEFORE") + 2 := by
  rw [wordEq (column "COL_EVENT_OWNER") (column "COL_BOUNDARY_COROUTINE_ID") (exported sel sat 1 rows1)]
  have h : (⟨k 1, ⟨-2, [(column "COL_BOUNDARY_COROUTINE_ID",1),(column "COL_NEXT_TOKEN_ID_BEFORE",-4)]⟩, k 0, 0⟩ :
      Row Params.v1Modulus).Holds (circuit.env w) := gated on (exported sel sat 1 rows1)
  simp [Row.holds_bilinear, k, Lin.eval] at h
  have eqn : circuit.env w (column "COL_BOUNDARY_COROUTINE_ID") = 4 * circuit.env w (column "COL_NEXT_TOKEN_ID_BEFORE") + 2 :=
    solveTarget _ _ 2 h
  have bound := nextTokenBound sat
  unfold word
  rw [eqn]
  simp only [Fin.val_add, Fin.val_mul]
  change ((((4 * _) % Params.v1Modulus + 2) % Params.v1Modulus : Nat) : Int) = _
  unfold Params.v1Modulus
  omega

private theorem bump {w : circuit.Assignment} {a b c : Nat} (bound : (circuit.env w b).val < 2^32)
    (bit : circuit.env w c = 0 ∨ circuit.env w c = 1)
    (h : (⟨lc [(a,1),(b,-1),(c,-1)], k 1, k 0, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w)) :
    word w a = word w b + word w c := by
  have eq : circuit.env w a = circuit.env w b + circuit.env w c := by
    apply sub_eq_zero.mp
    simpa [Row.holds_bilinear, lc, k, Lin.eval, sub_eq_add_neg, add_comm, add_left_comm, add_assoc] using h
  rcases bit with off | on
  · simp [word, eq, off]
  · rw [show word w c = 1 from congrArg (fun x : F => (x.val : Int)) on]
    exact incWord bound (on ▸ eq : circuit.env w a = circuit.env w b + 1)

theorem allocators {w} (sel : Selected .setStorage w) (sat : circuit.Sat w) :
    word w (column "COL_NEXT_UTXO_ID_AFTER") = word w (column "COL_NEXT_UTXO_ID_BEFORE") + word w utxo ∧
    word w (column "COL_NEXT_TOKEN_ID_AFTER") = word w (column "COL_NEXT_TOKEN_ID_BEFORE") + word w token := by
  have bits := kind sel sat
  exact ⟨bump (nextUtxoBound sat) (by tauto) (exported sel sat 1 rows1),
    bump (nextTokenBound sat) (by tauto) (exported sel sat 1 rows1)⟩

end StorageRows
