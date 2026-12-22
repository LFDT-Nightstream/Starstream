import TraceRefinement.Statement
import TraceRefinement.Circuit.CoordinatorRows

/-! Resource argument decoding and validation shared by CallCoordinator and EnterCall. -/

open StarstreamCircuit Starstream CircuitRow
open ResourceRows (resourceSlots)

namespace TraceRefinement.Proof

set_option maxRecDepth 8192

def argument (w : circuit.Assignment) (i : Nat) : ResourceArgument :=
  { kind := CoordinatorRows.kind w i, handle := word w (column "COL_CALL_HANDLE" i) }

theorem indexOfArgument {w i} (hi : i ∈ Slots.indices (resourceArguments w)) :
    ∃ j : Fin resourceSlots, i = (j.val : Int) := by
  simp [resourceArguments, Slots.length] at hi
  exact ⟨⟨i.toNat, by omega⟩, by simp; omega⟩

theorem argumentAt (w) (i : Fin resourceSlots) :
    Slots.nth (resourceArguments w) i.val = argument w i := by
  fin_cases i <;> rfl

theorem validResources {op w} (which : op = .callCoordinator ∨ op = .enterCall)
    (sel : ExecutionRows.Selected op w) (satisfied : circuit.Sat w) :
    valid_resources (resourceArguments w) = true := by
  have size : (resourceArguments w).length = RESOURCE_SLOTS := by
    simp only [resourceArguments, List.length_map, List.length_range]; decide
  unfold valid_resources
  rw [Bool.and_eq_true, List.all_eq_true]
  refine ⟨by simp [size], ?_⟩
  rintro ⟨arg, i⟩ hi
  have hit := List.mk_mem_zipIdx_iff_getElem?.mp hi
  have bound := (List.getElem?_eq_some_iff.mp hit).1
  let j : Fin resourceSlots := ⟨i, by simpa [resourceArguments] using bound⟩
  have atJ : arg = argument w j := by
    rw [← argumentAt, Slots.nth_eq, ite_eq_right (by omega), Int.toNat_natCast, hit]; rfl
  subst arg
  simp only [Bool.and_eq_true, Bool.or_eq_true, beq_iff_eq, decide_eq_true_eq, bne_iff_ne]
  obtain ⟨lo,hi⟩ := CoordinatorRows.kindRange which sel satisfied j
  refine ⟨⟨⟨⟨?_, lo⟩, hi⟩, ?_⟩, ?_⟩
  · simp only [is_u32, Bool.and_eq_true, decide_eq_true_eq]
    exact CoordinatorRows.handleBound satisfied j
  · by_cases zero : CoordinatorRows.kind w j = 0
    · exact Or.inr (CoordinatorRows.unused which sel satisfied j zero).1
    · exact Or.inl zero
  · by_cases first : i = 0
    · exact Or.inl (Or.inl first)
    by_cases zero : CoordinatorRows.kind w j = 0
    · exact Or.inl (Or.inr zero)
    right
    let prev : Fin resourceSlots := ⟨i - 1, by have : i < resourceSlots := j.isLt; omega⟩
    have eq := argumentAt w prev
    simp only [Slots.nth_eq, ite_eq_right (show ¬ (prev.val : Int) < 0 by omega), Int.toNat_natCast,
      List.getElem?_eq_getElem (show prev.val < (resourceArguments w).length by unfold prev; simp; omega),
      Option.getD_some] at eq
    simp [prev] at eq
    rw [List.getElem?_eq_getElem (by omega), eq]
    simpa [prev, j, argument] using CoordinatorRows.previousUsed which sel satisfied j first zero

end TraceRefinement.Proof
