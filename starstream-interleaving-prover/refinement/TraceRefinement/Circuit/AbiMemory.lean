import TraceRefinement.Circuit.MethodMembership
import TraceRefinement.Circuit.OutputRows

open StarstreamCircuit CircuitRow PGLApplication ExecutionRows
open ProtogaLattice ProtogaLattice.Exec.Circuit
open ProtogaLattice.Protocols.Memory.MemoryTrace

namespace MethodMemory

set_option maxRecDepth 8192
set_option maxHeartbeats 1500000

private def k (v : F) : Lin Params.v1Modulus := ⟨v, []⟩

private theorem appendOff {op w} (other : ¬appends op) (sel : Selected op w) (sat : circuit.Sat w) :
    circuit.memoryWitness w appendGate = 0 := by
  change ((circuit.env w appendGate).val : Int) = 0
  rw [appendEq sel sat, ite_eq_right other]; rfl

theorem ordinalStable {op w m f} (other : ¬appends op) (sel : Selected op w) (sat : circuit.Sat w)
    (replay : Replay m (circuit.events w) f) : f byOrdinal = m byOrdinal :=
  (EffectPorts.noWrite replay byOrdinal appendGate (appendOff other sel sat) (by decide)).1

/-- Both registration opcodes write a dictionary slot at the previous count. -/
theorem ordinalWrite {op w m f} (which : appends op) (sel : Selected op w) (sat : circuit.Sat w)
    (replay : Replay m (circuit.events w) f) :
    f byOrdinal = update m byOrdinal [word w index, word w before]
      (word w (column "COL_METHOD_INDEX")) byOrdinal := by
  have on : circuit.env w appendGate = 1 := (appendEq sel sat).trans (ite_eq_left which)
  exact (EffectPorts.checkedWrite (id := byOrdinal) (cs := [index, before]) (v := column "COL_METHOD_INDEX")
    (prior := none) (g := appendGate) replay [] (by simp) (by decide) (by decide)
    (congrArg (fun x : F => (x.val : Int)) on)).2

/-- The cursor has already advanced past the output whose ABI is being read. -/
theorem readOrdinal {w m f} (sel : Selected .readAbi w) (sat : circuit.Sat w)
    (replay : Replay m (circuit.events w) f) :
    m byOrdinal [word w OutputRows.cursor - 1, word w OutputRows.ordinal] =
      some (word w (column "COL_METHOD_INDEX")) := by
  let cid := column "COL_BOUNDARY_COROUTINE_ID"
  have a : (⟨k 1, ⟨3, [(cid,1),(OutputRows.cursor,-4)]⟩, k 0, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) :=
    exported sel sat 1 rows1
  have b : (⟨k 1, ⟨-1, [(cid,1),(index,-4)]⟩, k 0, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) :=
    exported sel sat 1 rows1
  simp [Row.holds_bilinear, k, Lin.eval] at a b
  have eq : word w OutputRows.cursor = word w index + 1 := incWord (indexBound sat) (lastIndex _ _ _ a b)
  rw [eq, Int.add_sub_cancel]
  exact (EffectPorts.noWrite replay byOrdinal appendGate (appendOff (by decide) sel sat) (by decide)).2 _ _
    (EffectPorts.readEvent (cs := [index, OutputRows.ordinal]) (v := column "COL_METHOD_INDEX")
      (on := EffectPorts.on sel) (by decide))

theorem readLookup {w} (sel : Selected .readAbi w) (sat : circuit.Sat w) :
    circuit.env w (column "COL_METHOD_LOOKUP") = 1 := by
  apply fixedValue
  have h : (⟨⟨-1, [(column "COL_METHOD_LOOKUP",1)]⟩, k 1, k 0, 0⟩ :
      Row Params.v1Modulus).Holds (circuit.env w) := exported sel sat 1 rows1
  rw [Row.holds_bilinear] at h ⊢
  exact (mul_comm _ _).trans h

end MethodMemory
