import TraceRefinement.Spec.CallStack
import TraceRefinement.Circuit.CircuitRow
import TraceRefinement.Bridge.Encoding

/-! How the call-stack memories describe the Quint call stack. Frame `i` of the stack lives at
address `i` of each per-field memory. -/

open lean_bridge NightstreamFPrime.Spec.Nebula.MemoryTrace

namespace TraceRefinement

/-- The frame memories at address `i` describe `frame`. As in `ScopeTables`, a cell that was
never written says nothing. -/
structure FrameCells (m : MemoryState) (i : Int) (frame : CallFrame) : Prop where
  caller : ∀ v, m CallStackMemory.caller [i] = some v → v = coroutineCode frame.caller
  isEffect : ∀ v, m CallStackMemory.isEffect [i] = some v → (v = 1 ↔ frame.kind = .EffectCall)
  savedPhase : ∀ v, m CallStackMemory.savedPhase [i] = some v → v = phaseCode frame.saved_phase
  savedHead : ∀ v, m CallStackMemory.savedHead [i] = some v → v = headCode frame.saved_effect_head
  savedDepth : ∀ v, m CallStackMemory.savedDepth [i] = some v → v = frame.saved_effect_depth

def CallFrames (m : MemoryState) (stack : List CallFrame) : Prop :=
  ∀ (i : Nat) (frame : CallFrame), stack[i]? = some frame → FrameCells m i frame

theorem CallFrames.keep {m f : MemoryState} {stack} (frames : CallFrames m stack)
    (same : f CallStackMemory.caller = m CallStackMemory.caller ∧ f CallStackMemory.isEffect = m CallStackMemory.isEffect ∧
      f CallStackMemory.savedPhase = m CallStackMemory.savedPhase ∧ f CallStackMemory.savedHead = m CallStackMemory.savedHead ∧
      f CallStackMemory.savedDepth = m CallStackMemory.savedDepth) : CallFrames f stack := by
  obtain ⟨c, e, p, h, d⟩ := same
  intro i frame lookup
  obtain ⟨fc, fe, fp, fh, fd⟩ := frames i frame lookup
  exact ⟨c ▸ fc, e ▸ fe, p ▸ fp, h ▸ fh, d ▸ fd⟩

theorem CallFrames.top {m stack} (frames : CallFrames m stack) (nonempty : 0 < stack.length) :
    FrameCells m ((stack.length : Int) - 1) («utils::last» stack) := by
  have cells := frames (stack.length - 1) _ (List.getElem?_eq_getElem (by omega))
  rw [lastFrame nonempty]
  rwa [show ((stack.length - 1 : Nat) : Int) = (stack.length : Int) - 1 by omega] at cells

/-- A push that writes the five fields of `frame` at the next free address extends the stack. -/
theorem CallFrames.push {m f : MemoryState} {stack} (frames : CallFrames m stack) (frame : CallFrame)
    {c e p h d : Int}
    (writes : ∀ a,
      (f CallStackMemory.caller a = if a = [(stack.length : Int)] then some c else m CallStackMemory.caller a) ∧
      (f CallStackMemory.isEffect a = if a = [(stack.length : Int)] then some e else m CallStackMemory.isEffect a) ∧
      (f CallStackMemory.savedPhase a = if a = [(stack.length : Int)] then some p else m CallStackMemory.savedPhase a) ∧
      (f CallStackMemory.savedHead a = if a = [(stack.length : Int)] then some h else m CallStackMemory.savedHead a) ∧
      (f CallStackMemory.savedDepth a = if a = [(stack.length : Int)] then some d else m CallStackMemory.savedDepth a))
    (cells : c = coroutineCode frame.caller ∧ (e = 1 ↔ frame.kind = .EffectCall) ∧ p = phaseCode frame.saved_phase ∧
      h = headCode frame.saved_effect_head ∧ d = frame.saved_effect_depth) :
    CallFrames f (stack ++ [frame]) := by
  intro i g lookup
  by_cases old : i < stack.length
  · rw [List.getElem?_append_left old] at lookup
    have other : (i : Int) ≠ (stack.length : Int) := by omega
    obtain ⟨wc, we, wp, wh, wd⟩ := writes [(i : Int)]
    obtain ⟨fc, fe, fp, fh, fd⟩ := frames i g lookup
    simp only [List.cons.injEq, other, and_true, ↓reduceIte] at wc we wp wh wd
    exact ⟨wc ▸ fc, we ▸ fe, wp ▸ fp, wh ▸ fh, wd ▸ fd⟩
  · have bound := (List.getElem?_eq_some_iff.mp lookup).choose
    have fresh : i = stack.length := by simp at bound; omega
    subst i
    have new : g = frame := by simpa using lookup.symm
    subst g
    obtain ⟨wc, we, wp, wh, wd⟩ := writes [(stack.length : Int)]
    simp only [↓reduceIte] at wc we wp wh wd
    obtain ⟨hc, he, hp, hh, hd⟩ := cells
    constructor
    · intro v cell; rw [wc] at cell; rw [← Option.some.inj cell]; exact hc
    · intro v cell; rw [we] at cell; rw [← Option.some.inj cell]; exact he
    · intro v cell; rw [wp] at cell; rw [← Option.some.inj cell]; exact hp
    · intro v cell; rw [wh] at cell; rw [← Option.some.inj cell]; exact hh
    · intro v cell; rw [wd] at cell; rw [← Option.some.inj cell]; exact hd

/-- Recording a handler's result changes none of the fields held in memory. -/
theorem CallFrames.result {m stack} (frames : CallFrames m stack) (result : List Int) :
    CallFrames m (stack.set (stack.length - 1) { «utils::last» stack with expected_result := result }) := by
  intro i frame lookup
  by_cases top : stack.length - 1 = i
  · subst i
    have bound : stack.length - 1 < stack.length := by
      have := (List.getElem?_eq_some_iff.mp lookup).choose
      simpa using this
    have eq : frame = { «utils::last» stack with expected_result := result } := by
      simpa [bound] using lookup.symm
    obtain ⟨fc, fe, fp, fh, fd⟩ := frames (stack.length - 1) _ (List.getElem?_eq_getElem bound)
    rw [← lastFrame (by omega)] at fc fe fp fh fd
    subst frame
    exact ⟨fc, fe, fp, fh, fd⟩
  · exact frames i frame (by rwa [List.getElem?_set_ne top] at lookup)

theorem CallFrames.pop {m stack} (frames : CallFrames m stack) (n : Nat) : CallFrames m (stack.take n) := by
  intro i frame lookup
  rw [List.getElem?_take] at lookup
  split at lookup
  · exact frames i frame lookup
  · cases lookup

end TraceRefinement
