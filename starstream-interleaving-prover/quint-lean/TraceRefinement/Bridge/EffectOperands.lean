import TraceRefinement.Circuit.CircuitRow
import RangeRows
import TraceRefinement.Spec.EffectActions

open StarstreamCircuit CircuitRow

namespace EffectOperands

def frameId (w : circuit.Assignment) := word w (column "COL_EFFECT_FRAME_ID")

/-- Rust's EventIdentity::to_hex writes the high u32 first within each u64 pair. -/
def identity (limb : Nat → Nat) : String := String.ofList <|
  [1, 0, 3, 2, 5, 4, 7, 6].flatMap fun i =>
    let digits := Nat.toDigits 16 (limb i)
    List.replicate (8 - digits.length) '0' ++ digits

/-- An identity depends only on its eight limbs. -/
theorem identity_congr {f g : Nat → Nat} (same : ∀ i : Fin 8, f i = g i) : identity f = identity g := by
  have agree : ∀ i ∈ [1, 0, 3, 2, 5, 4, 7, 6], f i = g i := by
    intro i member
    have bound : i < 8 := by simp at member; omega
    exact same ⟨i, bound⟩
  unfold identity
  congr 1
  apply List.flatMap_congr
  intro i member
  simp only [agree i member]

def effect (w : circuit.Assignment) :=
  identity fun i => (circuit.env w (column "COL_METHOD_HASH_VALUE" i)).val

/-- The Rust-to-Quint bridge represents each Goldilocks word by its centered integer. -/
def centered (x : Int) : Int := if x ≤ 9223372034707292160 then x else x - 18446744069414584321

def limb (i : Nat) := column "COL_CALL_STACK_EXPECTED_ARG_VALUE" i
def decodeArguments (get : Nat → Int) : List Int :=
  (List.range 4).map fun i => centered (get (2*i) + 2^32 * get (2*i+1))

def arguments (w : circuit.Assignment) :=
  (List.range 4).map (fun i => centered (word w (column "COL_ARGUMENT_ROOT" i)))

example : identity (fun i => [0x89abcdef, 0x1234567, 0, 1, 2, 0, 0xffffffff, 0][i]!) =
    "0123456789abcdef0000000100000000000000000000000200000000ffffffff" := by decide

open RangeRows NightstreamFPrime.Application NightstreamFPrime.Layout.R1CS NightstreamFPrime.Spec
open lean_bridge

set_option maxRecDepth 8192
set_option maxHeartbeats 1000000

private def packChunk (i : Fin 8) := [rows60, rows61, rows62, rows63][i.val / 2]!

private theorem limbBound {w} (satisfied : circuit.Sat w) (i : Fin 8) : (circuit.env w (limb i)).val < 2^32 := by
  let ts := termsFor (packChunk i) "COL_CALL_STACK_EXPECTED_ARG_VALUE" (limb i)
  apply bounded w satisfied _ _ ts
  · have member : ∀ j : Fin 8, (⟨lc (termsFor (packChunk j) "COL_CALL_STACK_EXPECTED_ARG_VALUE" (limb j)),
        varLC one, varLC (limb j)⟩ : Row) ∈ (packChunk j).map TaggedRow.row := by decide
    exact fromChunk _ rfl (60 + i.val/2) (chunk := packChunk i) (by fin_cases i <;> rfl) (member i)
  · have member : ∀ j : Fin 8, ∀ t ∈ termsFor (packChunk j) "COL_CALL_STACK_EXPECTED_ARG_VALUE" (limb j),
        bitRow t.1 ∈ (packChunk j).map TaggedRow.row ∨
        bitRow t.1 ∈ ([rows59, rows60, rows61, rows62][j.val/2]!).map TaggedRow.row := by decide
    intro t ht
    rcases member i t ht with h | h
    · exact fromChunk _ rfl (60 + i.val/2) (chunk := packChunk i) (by fin_cases i <;> rfl) h
    · exact fromChunk _ rfl (59 + i.val/2) (chunk := [rows59, rows60, rows61, rows62][i.val/2]!)
        (by fin_cases i <;> rfl) h
  · have weights : ∀ j : Fin 8, ((termsFor (packChunk j) "COL_CALL_STACK_EXPECTED_ARG_VALUE" (limb j)).map
        (fun t => t.2.val)).sum < 2^32 := by decide
    exact weights i

private def maxFlag (i : Nat) := column "COL_CANONICAL_HIGH_MAX" (8+i)
private def inverse (i : Nat) := column "COL_CANONICAL_HIGH_INV" (8+i)

private def rawArgument (w : circuit.Assignment) (i : Nat) :=
  word w (limb (2*i)) + 2^32 * word w (limb (2*i+1))

private theorem canonicalArgument {w} (satisfied : circuit.Sat w) (i : Fin 4) :
    0 ≤ rawArgument w i ∧ rawArgument w i < 18446744069414584321 := by
  let zeroTest (j : Fin 4) : Row := ⟨lc [(limb (2*j.val+1),1),(one,-4294967295)],
    varLC (inverse j), lc [(one,1),(maxFlag j,-1)]⟩
  let canonical (j : Fin 4) : Row := ⟨varLC (limb (2*j.val)), varLC (maxFlag j), lc []⟩
  have mem : ∀ j : Fin 4, zeroTest j ∈ rows6.map TaggedRow.row ∧ canonical j ∈ rows6.map TaggedRow.row := by decide
  have flag := satisfied.2 _ (fromChunk _ rfl 6 rfl (mem i).1)
  have low := satisfied.2 _ (fromChunk _ rfl 6 rfl (mem i).2)
  have oneEq : circuit.env w one = 1 := satisfied.1
  simp [zeroTest, canonical, Row.Holds, varLC, lc, LinearCombination.eval, oneEq] at flag low
  have ih := i.isLt
  have lo := limbBound satisfied ⟨2*i.val, by omega⟩
  have hi := limbBound satisfied ⟨2*i.val+1, by omega⟩
  have last : (circuit.env w (limb (2*i.val+1))).val = 4294967295 →
      (circuit.env w (limb (2*i.val))).val = 0 := by
    intro eq
    have hv : circuit.env w (limb (2*i.val+1)) = 4294967295 := Fin.ext eq
    rw [hv] at flag
    have on : circuit.env w (maxFlag i) = 1 := by
      apply Eq.symm
      apply sub_eq_zero.mp
      simpa [sub_eq_add_neg] using flag.symm
    rw [on, mul_one] at low
    rw [low]
    rfl
  dsimp only [Fin.val_mk] at lo hi
  unfold rawArgument word
  omega

/-- The canonical pair of stack RAM limbs packs to the committed argument word
as an integer. Its Goldilocks bound also rules out wrap in the circuit field. -/
private theorem rootEq {w} (satisfied : circuit.Sat w) (i : Fin 4) :
    word w (column "COL_ARGUMENT_ROOT" i) = rawArgument w i := by
  let row (j : Fin 4) : Row := ⟨lc [(column "COL_ARGUMENT_ROOT" j,1),(limb (2*j.val),-1),
    (limb (2*j.val+1),-4294967296)], varLC one, lc []⟩
  have member : ∀ j : Fin 4, row j ∈ rows6.map TaggedRow.row := by decide
  have h := satisfied.2 _ (fromChunk _ rfl 6 rfl (member i))
  have oneEq : circuit.env w one = 1 := satisfied.1
  have eq : circuit.env w (column "COL_ARGUMENT_ROOT" i) =
      circuit.env w (limb (2*i.val)) + 4294967296*circuit.env w (limb (2*i.val+1)) := by
    apply sub_eq_zero.mp
    simpa [row, Row.Holds, lc, varLC, LinearCombination.eval, oneEq, sub_eq_add_neg, add_assoc, add_comm, add_left_comm] using h
  have bound := (canonicalArgument satisfied i).2
  unfold rawArgument word at *
  rw [eq]
  simp only [Fin.val_add, Fin.val_mul]
  change (((_ + 4294967296 * _ % fieldModulus) % fieldModulus : Nat) : Int) = _
  unfold fieldModulus
  omega

theorem argumentsFromLimbs {w} (satisfied : circuit.Sat w) :
    arguments w = decodeArguments (fun i => word w (limb i)) := by
  apply List.map_congr_left
  intro i hi
  exact congrArg centered (rootEq satisfied ⟨i, List.mem_range.mp hi⟩)

private theorem centeredBound {w} (satisfied : circuit.Sat w) (i : Fin 4) :
    let x := centered (word w (column "COL_ARGUMENT_ROOT" i))
    (-9223372034707292160 ≤ x ∧ x ≤ 9223372034707292160) := by
  have bound := canonicalArgument satisfied i
  rw [rootEq satisfied i]
  unfold centered
  split <;> omega

private theorem validFour (v : Nat → Int)
    (bounds : ∀ i : Fin 4, -9223372034707292160 ≤ v i ∧ v i ≤ 9223372034707292160) :
    «starstream::valid_value» ((List.range 4).map v) = true := by
  change «starstream::valid_value» [v 0,v 1,v 2,v 3] = true
  simp [«starstream::valid_value», «starstream::FIELD_HALF», Quint.List.length]
  repeat' constructor
  all_goals apply decide_eq_true
  exacts [(bounds 0).1, (bounds 0).2, (bounds 1).1, (bounds 1).2, (bounds 2).1, (bounds 2).2,
    (bounds 3).1, (bounds 3).2]

theorem validArguments {w} (satisfied : circuit.Sat w) : «starstream::valid_value» (arguments w) = true :=
  validFour _ (centeredBound satisfied)

end EffectOperands
