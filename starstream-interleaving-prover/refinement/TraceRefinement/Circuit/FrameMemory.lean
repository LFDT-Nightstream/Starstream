import TraceRefinement.Circuit.EffectPorts

/-! The per-frame memories of the call stack: who called, whether the frame is an effect frame,
and the phase and effect context to restore. Every push writes all of them at the new frame. -/

open StarstreamCircuit CircuitRow PGLApplication PGLApplication ProtogaLattice
open ProtogaLattice.Protocols.Memory.MemoryTrace ExecutionRows

namespace FrameMemory

set_option maxRecDepth 8192

def frame := column "COL_CALL_STACK_FRAME"
private def push := column "COL_CALL_STACK_PUSH"
private def pop := column "COL_CALL_STACK_POP"
def callTarget := column "COL_CALL_TARGET"
def isEffect := column "COL_CALL_FRAME_IS_EFFECT"
def constructor := column "COL_CALL_FRAME_CONSTRUCTOR"
def savedPhase := column "COL_CALL_FRAME_SAVED_PHASE"
def savedHead := column "COL_CALL_FRAME_SAVED_EFFECT_HEAD"
def savedDepth := column "COL_CALL_FRAME_SAVED_EFFECT_DEPTH"

private theorem gateOf {w : circuit.Assignment} {c : Nat} {v : F} (h : circuit.env w c = v) :
    circuit.memoryWitness w c = v.val := congrArg (fun x : F => (x.val : Int)) h

/-- A push fills every field of its frame and touches no other frame. -/
theorem pushWrites {op w m f} (pushes : op.pushes = true) (sel : Selected op w) (sat : circuit.Sat w)
    (replay : Replay m (circuit.events w) f) (a : Address) :
    (f CallStackMemory.caller a = if a = [word w frame] then some (word w (column "COL_CURR_BEFORE")) else m CallStackMemory.caller a) ∧
    (f CallStackMemory.isEffect a = if a = [word w frame] then some (word w isEffect) else m CallStackMemory.isEffect a) ∧
    (f CallStackMemory.constructor a = if a = [word w frame] then some (word w constructor) else m CallStackMemory.constructor a) ∧
    (f CallStackMemory.savedPhase a = if a = [word w frame] then some (word w savedPhase) else m CallStackMemory.savedPhase a) ∧
    (f CallStackMemory.savedHead a = if a = [word w frame] then some (word w savedHead) else m CallStackMemory.savedHead a) ∧
    (f CallStackMemory.savedDepth a = if a = [word w frame] then some (word w savedDepth) else m CallStackMemory.savedDepth a) := by
  have on : EffectPorts.gate w push := gateOf (pushGate pushes sel sat)
  exact ⟨EffectPorts.written (cs := [frame]) replay (by decide) (by decide) on a,
    EffectPorts.written (cs := [frame]) replay (by decide) (by decide) on a,
    EffectPorts.written (cs := [frame]) replay (by decide) (by decide) on a,
    EffectPorts.written (cs := [frame]) replay (by decide) (by decide) on a,
    EffectPorts.written (cs := [frame]) replay (by decide) (by decide) on a,
    EffectPorts.written (cs := [frame]) replay (by decide) (by decide) on a⟩

private theorem pushOff {op w} (other : op.pushes = false) (sel : Selected op w) (sat : circuit.Sat w) :
    circuit.memoryWitness w push = 0 := by
  have h := (stackGates sel sat).1
  simp only [other, Bool.false_eq_true, ↓reduceIte] at h
  exact gateOf h

/-- An opcode that does not push leaves the frame memories unchanged. -/
theorem stable {op w m f} (other : op.pushes = false) (sel : Selected op w) (sat : circuit.Sat w)
    (replay : Replay m (circuit.events w) f) :
    f CallStackMemory.caller = m CallStackMemory.caller ∧ f CallStackMemory.isEffect = m CallStackMemory.isEffect ∧
    f CallStackMemory.constructor = m CallStackMemory.constructor ∧
    f CallStackMemory.savedPhase = m CallStackMemory.savedPhase ∧ f CallStackMemory.savedHead = m CallStackMemory.savedHead ∧
    f CallStackMemory.savedDepth = m CallStackMemory.savedDepth := by
  have off := pushOff other sel sat
  exact ⟨(EffectPorts.noWrite replay _ push off (by decide)).1, (EffectPorts.noWrite replay _ push off (by decide)).1,
    (EffectPorts.noWrite replay _ push off (by decide)).1, (EffectPorts.noWrite replay _ push off (by decide)).1,
    (EffectPorts.noWrite replay _ push off (by decide)).1, (EffectPorts.noWrite replay _ push off (by decide)).1⟩

/-- Handler exit reads the effect flag and the saved effect context of the top frame. -/
theorem exitReads {w m f} (sel : Selected .exitEffectHandler w) (sat : circuit.Sat w)
    (replay : Replay m (circuit.events w) f) :
    m CallStackMemory.isEffect [word w frame] = some (word w isEffect) ∧
    m CallStackMemory.savedHead [word w frame] = some (word w savedHead) ∧
    m CallStackMemory.savedDepth [word w frame] = some (word w savedDepth) := by
  have off := pushOff (by decide) sel sat
  have on := EffectPorts.on sel
  refine ⟨?_, ?_, ?_⟩
  · exact (EffectPorts.noWrite replay CallStackMemory.isEffect push off (by decide)).2 _ _
      (EffectPorts.readEvent (cs := [frame]) (by decide : EffectPorts.hasRead CallStackMemory.isEffect [frame] isEffect Opcode.exitEffectHandler.selector = true) on)
  · exact (EffectPorts.noWrite replay CallStackMemory.savedHead push off (by decide)).2 _ _
      (EffectPorts.readEvent (cs := [frame]) (by decide : EffectPorts.hasRead CallStackMemory.savedHead [frame] savedHead Opcode.exitEffectHandler.selector = true) on)
  · exact (EffectPorts.noWrite replay CallStackMemory.savedDepth push off (by decide)).2 _ _
      (EffectPorts.readEvent (cs := [frame]) (by decide : EffectPorts.hasRead CallStackMemory.savedDepth [frame] savedDepth Opcode.exitEffectHandler.selector = true) on)

/-- Resume reads the caller, the effect flag and the saved phase of the frame it pops. -/
theorem resumeReads {w m f} (sel : Selected .resumeEffect w) (sat : circuit.Sat w)
    (replay : Replay m (circuit.events w) f) :
    m CallStackMemory.caller [word w frame] = some (word w callTarget) ∧
    m CallStackMemory.isEffect [word w frame] = some (word w isEffect) ∧
    m CallStackMemory.savedPhase [word w frame] = some (word w savedPhase) := by
  have off := pushOff (by decide) sel sat
  have on := EffectPorts.on sel
  have popOn : EffectPorts.gate w pop := gateOf (stackGates sel sat).2.2
  refine ⟨?_, ?_, ?_⟩
  · exact (EffectPorts.noWrite replay CallStackMemory.caller push off (by decide)).2 _ _
      (EffectPorts.readEvent (cs := [frame]) (by decide : EffectPorts.hasRead CallStackMemory.caller [frame] callTarget pop = true) popOn)
  · exact (EffectPorts.noWrite replay CallStackMemory.isEffect push off (by decide)).2 _ _
      (EffectPorts.readEvent (cs := [frame]) (by decide : EffectPorts.hasRead CallStackMemory.isEffect [frame] isEffect Opcode.resumeEffect.selector = true) on)
  · exact (EffectPorts.noWrite replay CallStackMemory.savedPhase push off (by decide)).2 _ _
      (EffectPorts.readEvent (cs := [frame]) (by decide : EffectPorts.hasRead CallStackMemory.savedPhase [frame] savedPhase Opcode.resumeEffect.selector = true) on)

/-- Receiving a call result or a resource handle reads the caller and the saved phase of the frame it pops. -/
theorem receiveReads {op w m f} (which : op = .receiveCallResult ∨ op = .receiveNewResourceHandle)
    (sel : Selected op w) (sat : circuit.Sat w)
    (replay : Replay m (circuit.events w) f) :
    m CallStackMemory.caller [word w frame] = some (word w callTarget) ∧
    m CallStackMemory.savedPhase [word w frame] = some (word w savedPhase) := by
  rcases which with rfl | rfl <;>
    exact ⟨(EffectPorts.noWrite replay CallStackMemory.caller push (pushOff (by decide) sel sat) (by decide)).2 _ _
      (EffectPorts.readEvent (cs := [frame]) (v := callTarget) (g := pop) (by decide)
        (gateOf (stackGates sel sat).2.2)),
      (EffectPorts.noWrite replay CallStackMemory.savedPhase push (pushOff (by decide) sel sat) (by decide)).2 _ _
        (EffectPorts.readEvent (cs := [frame]) (v := savedPhase) (on := EffectPorts.on sel) (by decide))⟩

/-- A return reads the caller, both frame flags and the saved local depth of the top frame. -/
theorem returnReads {w m f} (sel : Selected .returnCall w) (sat : circuit.Sat w)
    (replay : Replay m (circuit.events w) f) :
    m CallStackMemory.caller [word w frame] = some (word w callTarget) ∧
    m CallStackMemory.isEffect [word w frame] = some (word w isEffect) ∧
    m CallStackMemory.constructor [word w frame] = some (word w constructor) ∧
    m CallStackMemory.savedDepth [word w frame] = some (word w savedDepth) := by
  have off := pushOff (by decide) sel sat
  have on := EffectPorts.on sel
  refine ⟨?_, ?_, ?_, ?_⟩
  · exact (EffectPorts.noWrite replay CallStackMemory.caller push off (by decide)).2 _ _
      (EffectPorts.readEvent (cs := [frame]) (by decide : EffectPorts.hasRead CallStackMemory.caller [frame] callTarget Opcode.returnCall.selector = true) on)
  · exact (EffectPorts.noWrite replay CallStackMemory.isEffect push off (by decide)).2 _ _
      (EffectPorts.readEvent (cs := [frame]) (by decide : EffectPorts.hasRead CallStackMemory.isEffect [frame] isEffect Opcode.returnCall.selector = true) on)
  · exact (EffectPorts.noWrite replay CallStackMemory.constructor push off (by decide)).2 _ _
      (EffectPorts.readEvent (cs := [frame]) (by decide : EffectPorts.hasRead CallStackMemory.constructor [frame] constructor Opcode.returnCall.selector = true) on)
  · exact (EffectPorts.noWrite replay CallStackMemory.savedDepth push off (by decide)).2 _ _
      (EffectPorts.readEvent (cs := [frame]) (by decide : EffectPorts.hasRead CallStackMemory.savedDepth [frame] savedDepth Opcode.returnCall.selector = true) on)

/-- Program entry checks both flags of the top frame. -/
theorem enterCallReads {w m f} (sel : Selected .enterCall w) (sat : circuit.Sat w)
    (replay : Replay m (circuit.events w) f) :
    m CallStackMemory.isEffect [word w frame] = some (word w isEffect) ∧
    m CallStackMemory.constructor [word w frame] = some (word w constructor) := by
  have off := pushOff (by decide) sel sat
  have on := EffectPorts.on sel
  refine ⟨?_, ?_⟩
  · exact (EffectPorts.noWrite replay CallStackMemory.isEffect push off (by decide)).2 _ _
      (EffectPorts.readEvent (cs := [frame]) (by decide : EffectPorts.hasRead CallStackMemory.isEffect [frame] isEffect Opcode.enterCall.selector = true) on)
  · exact (EffectPorts.noWrite replay CallStackMemory.constructor push off (by decide)).2 _ _
      (EffectPorts.readEvent (cs := [frame]) (by decide : EffectPorts.hasRead CallStackMemory.constructor [frame] constructor Opcode.enterCall.selector = true) on)

/-- Constructor entry reads the constructor flag of the top frame. -/
theorem enterConstructorRead {minting w m f} (sel : Selected (constructorEntry minting) w) (sat : circuit.Sat w)
    (replay : Replay m (circuit.events w) f) :
    m CallStackMemory.constructor [word w frame] = some (word w constructor) := by
  have off := pushOff (by cases minting <;> decide) sel sat
  exact (EffectPorts.noWrite replay CallStackMemory.constructor push off (by decide)).2 _ _
    (EffectPorts.readEvent (cs := [frame]) (v := constructor) (on := EffectPorts.on sel)
      (by cases minting <;> decide))

end FrameMemory
