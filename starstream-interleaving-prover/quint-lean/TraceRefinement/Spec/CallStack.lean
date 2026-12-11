import TraceRefinement.Spec.EffectPath

/-! The call stack as a Lean list: the top frame, the frame update of a handler exit and the pop
of a resume, and how `RaisedFrames` follows them. -/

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

theorem RaisedFrames.top {arena stack} (raised : RaisedFrames arena stack) (nonempty : 0 < stack.length)
    (effect : («utils::last» stack).kind = .EffectCall) : SavedContext arena («utils::last» stack) :=
  raised _ (lastFrame_mem nonempty) effect

theorem RaisedFrames.result {arena stack} (raised : RaisedFrames arena stack) (result : List Int) :
    RaisedFrames arena (stack.set (stack.length - 1) { «utils::last» stack with expected_result := result }) := by
  intro frame member effect
  rcases List.mem_or_eq_of_mem_set member with old | rfl
  · exact raised frame old effect
  · have nonempty : 0 < stack.length := by
      cases stack with
      | nil => simp at member
      | cons => simp
    obtain ⟨phase, caller, head, scopes⟩ := raised.top nonempty effect
    exact ⟨phase, caller, head, scopes⟩

theorem RaisedFrames.pop {arena stack} (raised : RaisedFrames arena stack) (n : Nat) :
    RaisedFrames arena (stack.take n) :=
  fun frame member effect => raised frame (List.mem_of_mem_take member) effect

end TraceRefinement
