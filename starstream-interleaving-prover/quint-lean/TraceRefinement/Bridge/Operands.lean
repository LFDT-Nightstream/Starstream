import TraceRefinement.Circuit.CircuitRow
import RangeRows
import TraceRefinement.Spec.Actions

open StarstreamCircuit CircuitRow

namespace Operands

def effectFrameId (w : circuit.Assignment) := word w (column "COL_EFFECT_FRAME_ID")

/-- Rust's EventIdentity::to_hex writes the high u32 first within each u64 pair. -/
def decodeIdentity (limb : Nat → Nat) : String := String.ofList <|
  [1, 0, 3, 2, 5, 4, 7, 6].flatMap fun i =>
    let digits := Nat.toDigits 16 (limb i)
    List.replicate (8 - digits.length) '0' ++ digits

/-- An identity depends only on its eight limbs. -/
theorem decodeIdentity_congr {f g : Nat → Nat} (same : ∀ i : Fin 8, f i = g i) : decodeIdentity f = decodeIdentity g := by
  have agree : ∀ i ∈ [1, 0, 3, 2, 5, 4, 7, 6], f i = g i := by
    intro i member
    have bound : i < 8 := by simp at member; omega
    exact same ⟨i, bound⟩
  unfold decodeIdentity
  congr 1
  apply List.flatMap_congr
  intro i member
  simp only [agree i member]

def eventIdentity (w : circuit.Assignment) :=
  decodeIdentity fun i => (circuit.env w (column "COL_METHOD_HASH_VALUE" i)).val

/-- The Rust-to-Quint bridge represents each field word by its centered integer, which fits
Quint's signed 64-bit integers. -/
def centered (x : Int) : Int :=
  if x ≤ lean_bridge.«starstream::FIELD_HALF» then x else x - ProtogaLattice.Params.v1Modulus

/-- Quint's word range is the one the circuit's field has: the spec constant is half the exported
modulus. This fails if either side changes its field alone. -/
theorem fieldHalf :
    (lean_bridge.«starstream::FIELD_HALF» : Int) = (ProtogaLattice.Params.v1Modulus - 1) / 2 := by decide

def argumentLimb (i : Nat) := column "COL_CALL_STACK_EXPECTED_ARG_VALUE" i
def decodeArguments (get : Nat → Int) : List Int :=
  (List.range 4).map fun i => centered (get (2*i) + 2^32 * get (2*i+1))

def arguments (w : circuit.Assignment) :=
  (List.range 4).map (fun i => centered (word w (column "COL_ARGUMENT_ROOT" i)))

/-- A result root is read as four words, like an argument root, but straight from the row:
results travel in carried registers and have no 32-bit limbs. -/
def result (w : circuit.Assignment) :=
  (List.range 4).map (fun i => centered (word w (column "COL_RESULT_ROOT" i)))

example : decodeIdentity (fun i => [0x89abcdef, 0x1234567, 0, 1, 2, 0, 0xffffffff, 0][i]!) =
    "0123456789abcdef0000000100000000000000000000000200000000ffffffff" := by decide

open RangeRows PGLApplication ProtogaLattice ProtogaLattice.Exec.Circuit
open lean_bridge

set_option maxRecDepth 8192
set_option maxHeartbeats 1000000

private def packChunk (i : Fin 8) := [rows60, rows61, rows62, rows63][i.val / 2]!

private theorem argumentLimbBound {w} (satisfied : circuit.Sat w) (i : Fin 8) : (circuit.env w (argumentLimb i)).val < 2^32 := by
  let ts := termsFor (packChunk i) "COL_CALL_STACK_EXPECTED_ARG_VALUE" (argumentLimb i)
  apply bounded w satisfied _ _ ts
  · have member : ∀ j : Fin 8, (⟨lc (termsFor (packChunk j) "COL_CALL_STACK_EXPECTED_ARG_VALUE" (argumentLimb j)),
        varLC one, varLC (argumentLimb j), 0⟩ : Row Params.v1Modulus) ∈ (packChunk j).map TaggedRow.row := by decide
    exact fromChunk _ rfl (60 + i.val/2) (chunk := packChunk i) (by fin_cases i <;> rfl) (member i)
  · have member : ∀ j : Fin 8, ∀ t ∈ termsFor (packChunk j) "COL_CALL_STACK_EXPECTED_ARG_VALUE" (argumentLimb j),
        bitRow t.1 ∈ (packChunk j).map TaggedRow.row ∨
        bitRow t.1 ∈ ([rows59, rows60, rows61, rows62][j.val/2]!).map TaggedRow.row := by decide
    intro t ht
    rcases member i t ht with h | h
    · exact fromChunk _ rfl (60 + i.val/2) (chunk := packChunk i) (by fin_cases i <;> rfl) h
    · exact fromChunk _ rfl (59 + i.val/2) (chunk := [rows59, rows60, rows61, rows62][i.val/2]!)
        (by fin_cases i <;> rfl) h
  · have weights : ∀ j : Fin 8, ((termsFor (packChunk j) "COL_CALL_STACK_EXPECTED_ARG_VALUE" (argumentLimb j)).map
        (fun t => t.2.val)).sum < 2^32 := by decide
    exact weights i

private def maxFlag (i : Nat) := column "COL_CANONICAL_HIGH_MAX" (8+i)
private def inverse (i : Nat) := column "COL_CANONICAL_HIGH_INV" (8+i)
private def shifted (i : Nat) := column "COL_CANONICAL_LOW_SHIFTED" (8+i)

private def shiftChunk (i : Fin 4) := [rows104, rows105, rows105, rows106][i.val]!
private def shiftBits (i : Fin 4) := [rows104, rows104, rows105, rows105][i.val]!

private theorem shiftedBound {w} (satisfied : circuit.Sat w) (i : Fin 4) :
    (circuit.env w (shifted i)).val < 2^32 := by
  let ts := termsFor (shiftChunk i) "COL_CANONICAL_LOW_SHIFTED" (shifted i)
  apply bounded w satisfied _ _ ts
  · have member : ∀ j : Fin 4, (⟨lc (termsFor (shiftChunk j) "COL_CANONICAL_LOW_SHIFTED" (shifted j)),
        varLC one, varLC (shifted j), 0⟩ : Row Params.v1Modulus) ∈ (shiftChunk j).map TaggedRow.row := by decide
    exact fromChunk _ rfl ([104, 105, 105, 106][i.val]!) (chunk := shiftChunk i) (by fin_cases i <;> rfl) (member i)
  · have member : ∀ j : Fin 4, ∀ t ∈ termsFor (shiftChunk j) "COL_CANONICAL_LOW_SHIFTED" (shifted j),
        bitRow t.1 ∈ (shiftChunk j).map TaggedRow.row ∨ bitRow t.1 ∈ (shiftBits j).map TaggedRow.row := by decide
    intro t ht
    rcases member i t ht with h | h
    · exact fromChunk _ rfl ([104, 105, 105, 106][i.val]!) (chunk := shiftChunk i) (by fin_cases i <;> rfl) h
    · exact fromChunk _ rfl ([104, 104, 105, 105][i.val]!) (chunk := shiftBits i) (by fin_cases i <;> rfl) h
  · have weights : ∀ j : Fin 4, ((termsFor (shiftChunk j) "COL_CANONICAL_LOW_SHIFTED" (shifted j)).map
        (fun t => t.2.val)).sum < 2^32 := by decide
    exact weights i

private def rawArgument (w : circuit.Assignment) (i : Nat) :=
  word w (argumentLimb (2*i)) + 2^32 * word w (argumentLimb (2*i+1))

/-- The two limbs pack to an integer below the field modulus, 2^64 - 59: when the high limb is
maximal, the low limb plus 59 is still a u32. -/
private theorem canonicalArgument {w} (satisfied : circuit.Sat w) (i : Fin 4) :
    0 ≤ rawArgument w i ∧ rawArgument w i < 18446744073709551557 := by
  let zeroTest (j : Fin 4) : Row Params.v1Modulus := ⟨lc [(argumentLimb (2*j.val+1),1),(one,-4294967295)],
    varLC (inverse j), lc [(one,1),(maxFlag j,-1)], 0⟩
  let shift (j : Fin 4) : Row Params.v1Modulus := ⟨lc [(shifted j,1),(argumentLimb (2*j.val),-1),(maxFlag j,-59)], varLC one, lc [], 0⟩
  have mem : ∀ j : Fin 4, zeroTest j ∈ rows6.map TaggedRow.row ∧ shift j ∈ rows6.map TaggedRow.row := by decide
  have flag := satisfied.2 _ (fromChunk _ rfl 6 rfl (mem i).1)
  have low := satisfied.2 _ (fromChunk _ rfl 6 rfl (mem i).2)
  have oneEq : circuit.env w one = 1 := satisfied.1
  have sum : circuit.env w (shifted i) = circuit.env w (argumentLimb (2*i.val)) + 59*circuit.env w (maxFlag i) := by
    apply sub_eq_zero.mp
    simpa [shift, Row.holds_bilinear, lc, varLC, Lin.eval, oneEq, sub_eq_add_neg, add_assoc, add_comm,
      add_left_comm] using low
  simp [zeroTest, Row.holds_bilinear, varLC, lc, Lin.eval, oneEq] at flag
  have ih := i.isLt
  have lo := argumentLimbBound satisfied ⟨2*i.val, by omega⟩
  have hi := argumentLimbBound satisfied ⟨2*i.val+1, by omega⟩
  have room := shiftedBound satisfied i
  have last : (circuit.env w (argumentLimb (2*i.val+1))).val = 4294967295 →
      (circuit.env w (argumentLimb (2*i.val))).val + 59 < 4294967296 := by
    intro eq
    have hv : circuit.env w (argumentLimb (2*i.val+1)) = 4294967295 := Fin.ext eq
    rw [hv] at flag
    have on : circuit.env w (maxFlag i) = 1 := by
      apply Eq.symm
      apply sub_eq_zero.mp
      simpa [sub_eq_add_neg] using flag.symm
    rw [on, mul_one] at sum
    rw [sum] at room
    change ((circuit.env w (argumentLimb (2*i.val))).val + 59) % Params.v1Modulus < _ at room
    unfold Params.v1Modulus at room
    dsimp only [Fin.val_mk] at lo
    omega
  dsimp only [Fin.val_mk] at lo hi
  unfold rawArgument word
  omega

/-- The canonical pair of stack RAM limbs packs to the committed argument word
as an integer, with no wrap in the circuit field. -/
private theorem rootEq {w} (satisfied : circuit.Sat w) (i : Fin 4) :
    word w (column "COL_ARGUMENT_ROOT" i) = rawArgument w i := by
  let row (j : Fin 4) : Row Params.v1Modulus := ⟨lc [(column "COL_ARGUMENT_ROOT" j,1),(argumentLimb (2*j.val),-1),
    (argumentLimb (2*j.val+1),-4294967296)], varLC one, lc [], 0⟩
  have member : ∀ j : Fin 4, row j ∈ rows6.map TaggedRow.row := by decide
  have h := satisfied.2 _ (fromChunk _ rfl 6 rfl (member i))
  have oneEq : circuit.env w one = 1 := satisfied.1
  have eq : circuit.env w (column "COL_ARGUMENT_ROOT" i) =
      circuit.env w (argumentLimb (2*i.val)) + 4294967296*circuit.env w (argumentLimb (2*i.val+1)) := by
    apply sub_eq_zero.mp
    simpa [row, Row.holds_bilinear, lc, varLC, Lin.eval, oneEq, sub_eq_add_neg, add_assoc, add_comm, add_left_comm] using h
  have bound := (canonicalArgument satisfied i).2
  unfold rawArgument word at *
  rw [eq]
  simp only [Fin.val_add, Fin.val_mul]
  change (((_ + 4294967296 * _ % Params.v1Modulus) % Params.v1Modulus : Nat) : Int) = _
  unfold Params.v1Modulus
  omega

theorem argumentsFromLimbs {w} (satisfied : circuit.Sat w) :
    arguments w = decodeArguments (fun i => word w (argumentLimb i)) := by
  apply List.map_congr_left
  intro i hi
  exact congrArg centered (rootEq satisfied ⟨i, List.mem_range.mp hi⟩)

private theorem validFour (v : Nat → Int)
    (bounds : ∀ i : Fin 4, -9223372036854775778 ≤ v i ∧ v i ≤ 9223372036854775778) :
    «starstream::valid_value» ((List.range 4).map v) = true := by
  change «starstream::valid_value» [v 0,v 1,v 2,v 3] = true
  simp [«starstream::valid_value», «starstream::FIELD_HALF», Quint.List.length]
  repeat' constructor
  all_goals apply decide_eq_true
  exacts [(bounds 0).1, (bounds 0).2, (bounds 1).1, (bounds 1).2, (bounds 2).1, (bounds 2).2,
    (bounds 3).1, (bounds 3).2]

/-- Centering maps every element of the circuit field to a word Quint accepts. -/
private theorem validWords (w : circuit.Assignment) (col : Nat → Nat) :
    «starstream::valid_value» ((List.range 4).map fun i => centered (word w (col i))) = true := by
  apply validFour
  intro i
  have bound := (circuit.env w (col i)).isLt
  unfold centered «starstream::FIELD_HALF» word Params.v1Modulus at *
  split <;> omega

theorem validResult (w : circuit.Assignment) : «starstream::valid_value» (result w) = true :=
  validWords w _

theorem validArguments (w : circuit.Assignment) : «starstream::valid_value» (arguments w) = true :=
  validWords w _

end Operands
