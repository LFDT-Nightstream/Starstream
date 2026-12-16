import TraceRefinement.Bridge.EffectDictionary

open StarstreamCircuit CircuitRow PGLApplication PGLApplication ProtogaLattice
open PGLApplication ProtogaLattice ProtogaLattice.Exec.Circuit ProtogaLattice.Protocols.Memory.MemoryTrace
open RangeRows ExecutionRows Operands

namespace EffectFrame

set_option maxRecDepth 8192
set_option maxHeartbeats 1500000

def frame := column "COL_CALL_STACK_FRAME"
private def stride (i : Nat) := column "COL_CALL_STACK_MUL_STRIDE_8" i
def idx := column "COL_METHOD_INDEX"
private def raised := Opcode.raiseEffect.selector
private def entered := Opcode.enterEffectHandler.selector
private def skipped := Opcode.skipEffectHandler.selector

private def indices := [0,1,2,3,4,5,6,7]
private def argsMem : MemorySpec := ⟨CallStackMemory.effectArgument, .ram, indices.flatMap fun j =>
  [⟨[stride j], argumentLimb j, .write none, .when raised⟩, ⟨[stride j], argumentLimb j, .read, .when entered⟩]⟩
private def idxMem : MemorySpec := ⟨CallStackMemory.effectIndex, .ram,
  [⟨[frame],idx,.write none,.when raised⟩, ⟨[frame],idx,.read,.when entered⟩, ⟨[frame],idx,.read,.when skipped⟩]⟩

private def strideRow (i : Fin 8) : Row Params.v1Modulus :=
  ⟨lc [(frame,8),(one,Fin.ofNat Params.v1Modulus i.val),(stride i,-1)], varLC one, lc [], 0⟩

private theorem strideEq {w} (satisfied : circuit.Sat w) (bound : word w frame < 2^32) (i : Fin 8) :
    word w (stride i) = 8*word w frame + i := by
  have member : ∀ j : Fin 8, strideRow j ∈ rows2.map TaggedRow.row := by decide
  have h := satisfied.2 _ (fromChunk _ rfl 2 rfl (member i))
  have oneEq : circuit.env w one = 1 := satisfied.1
  simp [strideRow, Row.holds_bilinear, lc, varLC, Lin.eval, oneEq] at h
  have eq : 8*circuit.env w frame + Fin.ofNat Params.v1Modulus i.val = circuit.env w (stride i) := by
    apply sub_eq_zero.mp
    simpa [sub_eq_add_neg, add_assoc] using h
  unfold word at *
  rw [← eq]
  simp only [Fin.val_add, Fin.val_mul]
  change (((8 * _ % Params.v1Modulus + i.val % Params.v1Modulus) % Params.v1Modulus : Nat) : Int) = _
  have hi := i.isLt
  unfold Params.v1Modulus
  omega

/-- The concrete stack's index and all eight argument cells are populated by raise. -/
def Stored (m : MemoryState) (atFrame slot : Int) (limbs : Nat → Int) : Prop :=
  m CallStackMemory.effectIndex [atFrame] = some slot ∧ ∀ i : Fin 8, m CallStackMemory.effectArgument [8*atFrame+i] = some (limbs i)

theorem raiseStores {w m f} (sel : Selected .raiseEffect w) (satisfied : circuit.Sat w)
    (replay : Replay m (circuit.events w) f) :
    Stored f (word w frame) (word w idx) (fun i => word w (argumentLimb i)) := by
  have bound : word w frame < 2^32 := by
    rw [show word w frame = _ from writeFrameAddress rfl sel satisfied]
    unfold word
    exact_mod_cast stackBound satisfied
  have hot : circuit.memoryWitness w raised = 1 := EffectPorts.on sel
  have cold : circuit.memoryWitness w entered = 0 := EffectPorts.off sel (by decide : Opcode.enterEffectHandler ≠ .raiseEffect)
  have skipCold : circuit.memoryWitness w skipped = 0 := EffectPorts.off sel (by decide : Opcode.skipEffectHandler ≠ .raiseEffect)
  have col (c : Nat) : ((circuit.memoryWitness w).entries c).val = word w c := rfl
  change word w raised = 1 at hot
  change word w entered = 0 at cold
  change word w skipped = 0 at skipCold
  constructor
  · have h := ReplayFrame.replayCell replay CallStackMemory.effectIndex [word w frame]
    change _ = (eventsForRow circuit.catalog _).foldl _ _ at h
    rw [ReplayFrame.foldCatalog, show circuit.catalog.filter (fun m => m.memoryId == CallStackMemory.effectIndex) = [idxMem] by rfl] at h
    simpa [idxMem, eventsForRow, portEvent, active, hot, cold, skipCold, ReplayFrame.cellAfter, col] using h
  · intro i
    have h := ReplayFrame.replayCell replay CallStackMemory.effectArgument [8*word w frame + i]
    change _ = (eventsForRow circuit.catalog _).foldl _ _ at h
    rw [ReplayFrame.foldCatalog, show circuit.catalog.filter (fun m => m.memoryId == CallStackMemory.effectArgument) = [argsMem] by rfl] at h
    have addrs (j : Nat) (hj : j < 8) : word w (stride j) = 8*word w frame + j := strideEq satisfied bound ⟨j,hj⟩
    simp [argsMem, indices, eventsForRow, portEvent, active, hot, cold, col, ReplayFrame.cellAfter,
      addrs _ (by decide : 0 < 8), addrs _ (by decide : 1 < 8), addrs _ (by decide : 2 < 8),
      addrs _ (by decide : 3 < 8), addrs _ (by decide : 4 < 8), addrs _ (by decide : 5 < 8),
      addrs _ (by decide : 6 < 8), addrs _ (by decide : 7 < 8)] at h
    fin_cases i <;> simpa using h

theorem readIndex {op w m f} (which : op = .skipEffectHandler ∨ op = .enterEffectHandler)
    (sel : Selected op w) (replay : Replay m (circuit.events w) f) :
    m CallStackMemory.effectIndex [word w frame] = some (word w idx) := by
  have off : circuit.memoryWitness w raised = 0 := EffectPorts.off sel (by rcases which with rfl | rfl <;> decide)
  apply (EffectPorts.noWrite replay CallStackMemory.effectIndex raised off (by decide)).2
  rcases which with rfl | rfl
  · exact EffectPorts.readEvent (cs := [frame]) (by decide : EffectPorts.hasRead CallStackMemory.effectIndex [frame] idx skipped = true) (EffectPorts.on sel)
  · exact EffectPorts.readEvent (cs := [frame]) (by decide : EffectPorts.hasRead CallStackMemory.effectIndex [frame] idx entered = true) (EffectPorts.on sel)

theorem readArgs {w m f} (sel : Selected .enterEffectHandler w) (satisfied : circuit.Sat w)
    (replay : Replay m (circuit.events w) f) (i : Fin 8) :
    m CallStackMemory.effectArgument [8*word w frame + i] = some (word w (argumentLimb i)) := by
  have off : circuit.memoryWitness w raised = 0 := EffectPorts.off sel (by decide : Opcode.raiseEffect ≠ .enterEffectHandler)
  have bound : word w frame < 2^32 := by
    rw [show word w frame = _ from readFrameAddress rfl sel satisfied]
    have h := stackBound satisfied
    unfold word
    omega
  have port : ∀ j : Fin 8, EffectPorts.hasRead CallStackMemory.effectArgument [stride j] (argumentLimb j) entered = true := by decide
  rw [← strideEq satisfied bound i]
  exact (EffectPorts.noWrite replay CallStackMemory.effectArgument raised off (by decide)).2 _ _ (EffectPorts.readEvent (port i) (EffectPorts.on sel))

theorem keep {op w m f k i vals} (different : op ≠ .raiseEffect) (sel : Selected op w)
    (replay : Replay m (circuit.events w) f) (stored : Stored m i k vals) : Stored f i k vals := by
  have off : circuit.memoryWitness w raised = 0 := EffectPorts.off sel (Ne.symm different)
  unfold Stored
  rw [(EffectPorts.noWrite replay CallStackMemory.effectArgument raised off (by decide)).1, (EffectPorts.noWrite replay CallStackMemory.effectIndex raised off (by decide)).1]
  exact stored

end EffectFrame
