import SignerROM
import PopEffectHandlerFrame

open StarstreamCircuit CircuitRow RangeRows NightstreamFPrime.Application
open NightstreamFPrime.Layout.R1CS NightstreamFPrime.Spec

namespace ExecutionRows

set_option maxRecDepth 8192
set_option maxHeartbeats 1500000

inductive Opcode | assertSignedBy | popEffectHandlerFrame
deriving DecidableEq

def Opcode.selector : Opcode → Nat
  | .assertSignedBy => SignerROM.assertSignedBySelector
  | .popEffectHandlerFrame => PopEffectHandlerFrame.popEffectHandlerFrameSelector

private def oneHotRows := rows0.filter (·.label == "opcode selectors are one-hot")

def selectors :=
  match oneHotRows with
  | [r] => r.row.a.terms.map Prod.fst
  | _ => []

/-- Decode the opcode from the entire selector vector of the concrete row. -/
def Selected (op : Opcode) (w : circuit.Assignment) : Prop :=
  ∀ c ∈ selectors, circuit.env w c = if c = op.selector then 1 else 0

theorem Selected.active {op w} (h : Selected op w) : circuit.env w op.selector = 1 := by
  have mem : op.selector ∈ selectors := by cases op <;> decide
  simpa using h _ mem

private theorem countActive (env : Nat → F) (cs : List Nat)
    (bits : ∀ c ∈ cs, env c = 0 ∨ env c = 1) :
    (cs.map env).sum = Fin.ofNat fieldModulus (cs.filter (fun c => env c = 1)).length := by
  induction cs with
  | nil => rfl
  | cons c cs ih =>
    have tail := ih (fun _ h => bits _ (List.mem_cons_of_mem _ h))
    have hz : (0 : F) ≠ 1 := by decide
    rcases bits c List.mem_cons_self with h | h <;>
      simp [h, tail, hz, Nat.add_comm]
    exact Fin.add_ofNat (1 : F) _

theorem selectedOfActive {op w} (sat : circuit.Sat w) (active : circuit.env w op.selector = 1) :
    Selected op w := by
  have bitRows : ∀ c ∈ selectors, bitRow c ∈ rows47.map TaggedRow.row ∨
      bitRow c ∈ rows49.map TaggedRow.row ∨ bitRow c ∈ rows74.map TaggedRow.row := by decide
  have bits (c) (hc : c ∈ selectors) := bit_of_row w sat c (by
    rcases bitRows c hc with h | h | h
    · exact fromChunk _ rfl 47 rfl h
    · exact fromChunk _ rfl 49 rfl h
    · exact fromChunk _ rfl 74 rfl h)
  let sumRow : Row := ⟨lc (selectors.map (fun c => (c,1))), varLC one, varLC one⟩
  have mem : sumRow ∈ rows0.map TaggedRow.row := by decide
  have h := sat.2 _ (fromChunk _ rfl 0 rfl mem)
  have hone : circuit.env w one = 1 := sat.1
  simp [sumRow, Row.Holds, lc, varLC, LinearCombination.eval, hone, List.map_map, Function.comp_def] at h
  let live := selectors.filter (fun c => circuit.env w c = 1)
  have eq : Fin.ofNat fieldModulus live.length = 1 := (countActive _ _ bits).symm.trans h
  have small : live.length < fieldModulus := (List.length_filter_le ..).trans_lt (by decide : selectors.length < fieldModulus)
  have len := congrArg Fin.val eq
  change live.length % fieldModulus = 1 at len
  rw [Nat.mod_eq_of_lt small] at len
  obtain ⟨only, singleton⟩ := List.length_eq_one_iff.mp len
  have hop : op.selector ∈ selectors := by cases op <;> decide
  have memLive (c) (hc : c ∈ selectors) (on : circuit.env w c = 1) : c = only := by
    have member : c ∈ live := List.mem_filter.mpr ⟨hc, by simp [on]⟩
    simpa [singleton] using member
  intro c hc
  by_cases same : c = op.selector
  · simpa [same] using active
  · simp only [same, ↓reduceIte]
    rcases bits c hc with off | on
    · exact off
    · exact False.elim (same ((memLive c hc on).trans (memLive _ hop active).symm))

private def known (op : Opcode) (c : Nat) : Option F :=
  if c = circuit.oneColumn then some 1
  else if c ∈ selectors then some (if c = op.selector then 1 else 0) else none

private def specialize (op : Opcode) (ts : List (Nat × F)) : LinearCombination :=
  match ts with
  | [] => ⟨0, []⟩
  | (c, k) :: rest =>
    let tail := specialize op rest
    match known op c with
    | some v => ⟨k * v + tail.constant, tail.terms⟩
    | none => ⟨tail.constant, (c,k) :: tail.terms⟩

private theorem specialize_eval {op w} (sel : Selected op w) (one : circuit.env w circuit.oneColumn = 1)
    (ts : List (Nat × F)) : (specialize op ts).eval (circuit.env w) = (lc ts).eval (circuit.env w) := by
  induction ts with
  | nil => rfl
  | cons p rest ih =>
    obtain ⟨c,k⟩ := p
    simp [lc, LinearCombination.eval] at ih
    cases h : known op c with
    | none => simp [specialize, h, LinearCombination.eval, lc, ← ih, add_left_comm]
    | some v =>
      have hv : circuit.env w c = v := by
        unfold known at h
        split at h
        · rename_i he
          rw [he, one, ← Option.some.inj h]
        · split at h
          · rename_i hm
            exact (sel c hm).trans (Option.some.inj h)
          · contradiction
      simp [specialize, h, LinearCombination.eval, lc, hv, ← ih, add_assoc]

private def specializeRow (op : Opcode) (r : Row) : Row :=
  let reduce (l : LinearCombination) :=
    let s := specialize op l.terms
    { s with constant := l.constant + s.constant }
  ⟨reduce r.a, reduce r.b, reduce r.c⟩

private theorem specialized {op w} (sel : Selected op w) (sat : circuit.Sat w)
    {r : Row} {chunk : List TaggedRow} (n : Nat)
    (chunks : List (List TaggedRow)) (flattened : chunks.flatten = circuit.constraints)
    (idx : chunks[n]? = some chunk)
    (mem : r ∈ chunk.map (fun t => specializeRow op t.row)) : r.Holds (circuit.env w) := by
  obtain ⟨tag, ht, rfl⟩ := List.mem_map.mp mem
  have h := sat.2 _ (fromChunk chunks flattened n idx (List.mem_map_of_mem ht))
  have eval (l : LinearCombination) :
      (⟨l.constant + (specialize op l.terms).constant, (specialize op l.terms).terms⟩ :
        LinearCombination).eval (circuit.env w) = l.eval (circuit.env w) := by
    have e := specialize_eval sel sat.1 l.terms
    simpa [LinearCombination.eval, lc, add_assoc] using congrArg (l.constant + ·) e
  simpa only [Row.Holds, specializeRow, eval] using (show tag.row.Holds (circuit.env w) from h)

private def k (v : F) : LinearCombination := ⟨v, []⟩
private def delta (a b : Nat) := lc [(a,1),(b,-1)]

private theorem preserved {w : circuit.Assignment} (a b : Nat)
    (h : (⟨k 1, delta a b, k 0⟩ : Row).Holds (circuit.env w)) :
    word w a = word w b := by
  have eq : circuit.env w a = circuit.env w b := by
    apply sub_eq_zero.mp
    simpa [Row.Holds, k, delta, lc, LinearCombination.eval, sub_eq_add_neg] using h
  exact congrArg (fun x : F => (x.val : Int)) eq

/-- A row written out here holds once it is found in the named export chunk,
after substituting the opcode's selectors and the constant column. -/
local macro "exported" sel:term:max sat:term:max n:num chunk:term:max : term =>
  `(specialized $sel $sat $n _ rfl (chunk := $chunk) rfl (by decide))

private def plusOne (c : Nat) := (⟨1, [(c,-1)]⟩ : LinearCombination)

theorem phasePreserved {op w} (sel : Selected op w) (sat : circuit.Sat w) :
    word w (column "COL_CURR_PHASE_AFTER") = word w (column "COL_CURR_PHASE_BEFORE") := by
  apply preserved
  cases op <;> exact exported sel sat 5 rows5

theorem stackPreserved {op w} (sel : Selected op w) (sat : circuit.Sat w) :
    word w (column "COL_CALL_SP_AFTER") = word w (column "COL_CALL_SP_BEFORE") := by
  apply preserved
  cases op <;> exact exported sel sat 2 rows2

theorem signerHead {w} (sel : Selected .assertSignedBy w) (sat : circuit.Sat w) :
    word w (column "COL_EFFECT_HEAD_AFTER") = word w (column "COL_EFFECT_HEAD_BEFORE") := by
  apply preserved
  exact exported sel sat 5 rows5

theorem signerDepth {w} (sel : Selected .assertSignedBy w) (sat : circuit.Sat w) :
    word w (column "COL_EFFECT_DEPTH_AFTER") = word w (column "COL_EFFECT_DEPTH_BEFORE") := by
  apply preserved
  exact exported sel sat 5 rows5

theorem currPreserved {op w} (sel : Selected op w) (sat : circuit.Sat w) :
    word w (column "COL_CURR_AFTER") = word w (column "COL_CURR_BEFORE") := by
  have h : (⟨k 0, delta (column "COL_CALL_TARGET") (column "COL_CURR_BEFORE"), delta (column "COL_CURR_AFTER") (column "COL_CURR_BEFORE")⟩ : Row).Holds (circuit.env w) := by
    cases op <;> exact exported sel sat 1 rows1
  have eq : circuit.env w (column "COL_CURR_AFTER") = circuit.env w (column "COL_CURR_BEFORE") := by
    apply sub_eq_zero.mp
    simpa [Row.Holds, k, delta, lc, LinearCombination.eval, sub_eq_add_neg] using h.symm
  exact congrArg (fun x : F => (x.val : Int)) eq

theorem running {op w} (sel : Selected op w) (sat : circuit.Sat w) :
    word w (column "COL_TX_PHASE_BEFORE") = 1 ∧ word w (column "COL_TX_PHASE_AFTER") = 1 := by
  have before : (⟨k 1, ⟨-1, [((column "COL_TX_PHASE_BEFORE"),1)]⟩, k 0⟩ : Row).Holds (circuit.env w) := by
    cases op <;> exact exported sel sat 0 rows0
  have aft : (⟨k 1, ⟨-1, [((column "COL_TX_PHASE_AFTER"),1)]⟩, k 0⟩ : Row).Holds (circuit.env w) := by
    cases op <;> exact exported sel sat 0 rows0
  have get (c : Nat) (h : (⟨k 1, ⟨-1, [(c,1)]⟩, k 0⟩ : Row).Holds (circuit.env w)) :
      word w c = 1 := by
    have eq : circuit.env w c = 1 := by
      apply sub_eq_zero.mp
      simpa [Row.Holds, k, LinearCombination.eval, sub_eq_add_neg, add_comm] using h
    unfold word
    rw [eq]
    rfl
  exact ⟨get _ before, get _ aft⟩

private theorem nonzero {w : circuit.Assignment} {a inv : Nat}
    (h : (⟨varLC a, varLC inv, k 1⟩ : Row).Holds (circuit.env w)) : 0 < word w a := by
  have hn : circuit.env w a ≠ 0 := by
    intro hz
    simp [Row.Holds, varLC, lc, k, LinearCombination.eval, hz, fieldModulus] at h
  have hv : (circuit.env w a).val ≠ 0 := fun he => hn (Fin.ext he)
  unfold word
  omega

theorem stackPositive {op w} (sel : Selected op w) (sat : circuit.Sat w) : 0 < word w (column "COL_CALL_SP_BEFORE") := by
  apply nonzero (inv := column "COL_CALL_SP_BEFORE_INVERSE")
  cases op <;> exact exported sel sat 0 rows0

theorem popDepthPositive {w} (sel : Selected .popEffectHandlerFrame w) (sat : circuit.Sat w) :
    0 < word w (column "COL_EFFECT_DEPTH_BEFORE") := by
  apply nonzero (inv := column "COL_EFFECT_DEPTH_INVERSE")
  exact exported sel sat 5 rows5

theorem parentPort {w} (sel : Selected .popEffectHandlerFrame w) (sat : circuit.Sat w) :
    circuit.env w (column "COL_EFFECT_SCOPE_READ") = 1 := by
  have h : (⟨plusOne (column "COL_EFFECT_SCOPE_READ"), k 1, k 0⟩ : Row).Holds (circuit.env w) :=
    exported sel sat 5 rows5
  apply Eq.symm
  apply sub_eq_zero.mp
  simpa [Row.Holds, plusOne, k, LinearCombination.eval, sub_eq_add_neg] using h

private def phaseBefore := column "COL_CURR_PHASE_BEFORE"
/-- The range-check bits of the incoming phase, read off its packing row. -/
private def phaseBit (i : Nat) := (termsFor rows85 "COL_CURR_PHASE_BEFORE" phaseBefore)[i]!.1
private def middleBits := column "COL_PHASE_BEFORE_BITS_1_AND_2"

theorem guestPhase {op w} (sel : Selected op w) (sat : circuit.Sat w) : word w (column "COL_CURR_PHASE_BEFORE") < 6 := by
  have product : (⟨varLC (phaseBit 1), varLC (phaseBit 2), varLC middleBits⟩ : Row).Holds (circuit.env w) := by
    cases op <;> exact exported sel sat 5 rows5
  have gate : (⟨k 1, lc [(phaseBit 3,1),(middleBits,1)], k 0⟩ : Row).Holds (circuit.env w) := by
    cases op <;> exact exported sel sat 5 rows5
  have packed : (⟨lc [(phaseBit 0,1),(phaseBit 1,2),(phaseBit 2,4),(phaseBit 3,8)], k 1, varLC phaseBefore⟩ : Row).Holds (circuit.env w) := by
    cases op <;> exact exported sel sat 85 rows85
  simp [Row.Holds, varLC, lc, k, LinearCombination.eval] at product gate packed
  rw [← product] at gate
  unfold word
  change ((circuit.env w phaseBefore).val : Int) < 6
  rw [← packed]
  have bit (i : Nat) (h : bitRow (phaseBit i) ∈ rows85.map TaggedRow.row) :=
    bit_of_row w sat _ (fromChunk _ rfl 85 rfl h)
  rcases bit 0 (by decide) with h₀ | h₀ <;>
    rcases bit 1 (by decide) with h₁ | h₁ <;>
    rcases bit 2 (by decide) with h₂ | h₂ <;>
    rcases bit 3 (by decide) with h₃ | h₃ <;>
    rw [h₀,h₁,h₂,h₃] <;> rw [h₁,h₂,h₃] at gate <;>
    revert gate <;> decide

end ExecutionRows
