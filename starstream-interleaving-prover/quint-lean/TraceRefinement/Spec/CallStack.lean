import TraceRefinement.Spec.EffectPath

/-! The call stack as a Lean list: the top frame, the frame update of a handler exit and the pop
of a resume, and how `SavedFrames` follows them. -/

open lean_bridge

namespace TraceRefinement

/-- Tokens open no effect scopes and handle no effects. So while a token has the turn, the
local depth is zero and no handler result is waiting for its resume.

TODO: like `ArenaLinks`, this says nothing about the circuit. Prove it as an invariant of the
Quint transitions and drop it from `Represents`. -/
def TokenIdle (s : SpecState) : Prop :=
  ∀ i, s.state.curr = .Token i →
    s.state.effect_local_depth = 0 ∧ s.state.curr_cid_phase ≠ .EffectResumePending

theorem lastFrame {stack : List CallFrame} (nonempty : 0 < stack.length) :
    «utils::last» stack = stack[stack.length - 1] := by
  have idx : ((stack.length : Int) - 1).toNat = stack.length - 1 := by omega
  simp [«utils::last», Quint.List.nth, Quint.List.length, idx, List.getD_eq_getElem?_getD,
    show ¬(stack.length : Int) - 1 < 0 by omega]
  rw [List.getElem?_eq_getElem (by omega)]; rfl

theorem lastFrame_mem {stack : List CallFrame} (nonempty : 0 < stack.length) : «utils::last» stack ∈ stack := by
  rw [lastFrame nonempty]; exact List.getElem_mem _

/-- Handler exit rewrites the result of the top frame in place. -/
theorem stackAfterExit (s : SpecState) (result : List Int) :
    (afterExit s result).state.call_stack = s.state.call_stack.set (s.state.call_stack.length - 1)
      { «utils::last» s.state.call_stack with expected_result := result } := by
  have idx : ((s.state.call_stack.length : Int) - 1).toNat = s.state.call_stack.length - 1 := by omega
  simp [afterExit, Quint.List.replaceAt, Quint.List.length, idx]

theorem lastAfterExit (s : SpecState) (result : List Int) (nonempty : 0 < s.state.call_stack.length) :
    «utils::last» (afterExit s result).state.call_stack =
      { «utils::last» s.state.call_stack with expected_result := result } := by
  rw [stackAfterExit, lastFrame (by simpa using nonempty)]
  simp

/-- Resume drops the top frame. -/
theorem stackAfterResume (s : SpecState) (result : List Int) :
    (afterResume s result).state.call_stack = s.state.call_stack.take (s.state.call_stack.length - 1) := by
  have idx : ((s.state.call_stack.length : Int) - 1).toNat = s.state.call_stack.length - 1 := by omega
  simp [afterResume, «utils::pop_last», Quint.List.slice, Quint.List.length, idx]

/-- A call result is received by dropping the top frame, like a resume. -/
theorem stackAfterReceive (s : SpecState) (result : List Int) :
    (afterReceive s result).state.call_stack = s.state.call_stack.take (s.state.call_stack.length - 1) := by
  have idx : ((s.state.call_stack.length : Int) - 1).toNat = s.state.call_stack.length - 1 := by omega
  simp [afterReceive, «utils::pop_last», Quint.List.slice, Quint.List.length, idx]

theorem SavedFrames.resting {arena stack} (saved : SavedFrames arena stack) (nonempty : 0 < stack.length) :
    Resting («utils::last» stack).saved_phase :=
  (saved _ (lastFrame_mem nonempty)).1

theorem SavedFrames.top {arena stack} (saved : SavedFrames arena stack) (nonempty : 0 < stack.length)
    (effect : («utils::last» stack).kind = .EffectCall) : SavedContext arena («utils::last» stack) :=
  (saved _ (lastFrame_mem nonempty)).2 effect

theorem SavedFrames.result {arena stack} (saved : SavedFrames arena stack) (result : List Int) :
    SavedFrames arena (stack.set (stack.length - 1) { «utils::last» stack with expected_result := result }) := by
  intro frame member
  rcases List.mem_or_eq_of_mem_set member with old | rfl
  · exact saved frame old
  · have nonempty : 0 < stack.length := by
      cases stack with
      | nil => simp at member
      | cons => simp
    refine ⟨saved.resting nonempty, fun effect => ?_⟩
    obtain ⟨caller, head, scopes⟩ := saved.top nonempty effect
    exact ⟨caller, head, scopes⟩

theorem SavedFrames.pop {arena stack} (saved : SavedFrames arena stack) (n : Nat) :
    SavedFrames arena (stack.take n) :=
  fun frame member => saved frame (List.mem_of_mem_take member)

end TraceRefinement
