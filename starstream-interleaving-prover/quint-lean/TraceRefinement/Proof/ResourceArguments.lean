import TraceRefinement.Statement
import TraceRefinement.Circuit.CoordinatorRows

/-! Resource argument decoding and validation shared by CallCoordinator and EnterCall. -/

open StarstreamCircuit lean_bridge CircuitRow
open ResourceRows (resourceSlots)

namespace TraceRefinement.Proof

set_option maxRecDepth 8192

def argument (w : circuit.Assignment) (i : Nat) : Rec_handle_kind :=
  { kind := CoordinatorRows.kind w i, handle := word w (column "COL_CALL_HANDLE" i) }

theorem indexOfArgument {w i} (hi : i ∈ Quint.List.indices (resourceArguments w)) :
    ∃ j : Fin resourceSlots, i = (j.val : Int) := by
  simp [resourceArguments, Quint.List.length] at hi
  exact ⟨⟨i.toNat, by omega⟩, by simp; omega⟩

theorem argumentAt (w) (i : Fin resourceSlots) :
    Quint.List.nth (resourceArguments w) i.val = argument w i := by
  fin_cases i <;> rfl

theorem validResources {op w} (which : op = .callCoordinator ∨ op = .enterCall)
    (sel : ExecutionRows.Selected op w) (satisfied : circuit.Sat w) :
    «starstream::valid_resources» (resourceArguments w) = true := by
  simp only [«starstream::valid_resources», Bool.and_eq_true, decide_eq_true_eq, Bool.or_eq_true,
    Quint.Set.forall_eq_true]
  refine ⟨by simpa only [resourceArguments, Quint.List.length, List.length_map, List.length_range] using resourceSlotsEq, ?_⟩
  intro i hi
  obtain ⟨j, rfl⟩ := indexOfArgument hi
  rw [argumentAt]
  refine ⟨⟨⟨?_, CoordinatorRows.kindRange which sel satisfied j⟩, ?_⟩, ?_⟩
  · simp only [«starstream::is_u32», Bool.and_eq_true, decide_eq_true_eq]
    exact CoordinatorRows.handleBound satisfied j
  · by_cases zero : CoordinatorRows.kind w j = 0
    · exact Or.inr (CoordinatorRows.unused which sel satisfied j zero).1
    · exact Or.inl zero
  · by_cases first : j.val = 0
    · exact Or.inl (Or.inl (by simp [first]))
    by_cases zero : CoordinatorRows.kind w j = 0
    · exact Or.inl (Or.inr zero)
    right
    let prev : Fin resourceSlots := ⟨j.val - 1, by omega⟩
    rw [show (j.val : Int) - 1 = (prev.val : Int) by unfold prev; simp; omega, argumentAt]
    exact CoordinatorRows.previousUsed which sel satisfied j first zero

end TraceRefinement.Proof
