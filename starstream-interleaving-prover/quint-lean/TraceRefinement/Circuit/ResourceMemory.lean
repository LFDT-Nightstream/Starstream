import TraceRefinement.Circuit.ResourceRows
import TraceRefinement.Circuit.EffectPorts

open StarstreamCircuit CircuitRow PGLApplication ExecutionRows ResourceRows
open ProtogaLattice.Protocols.Memory.MemoryTrace

namespace ResourceMemory

set_option maxRecDepth 8192

theorem stable {op w m f} (other : ¬instantiates op) (sel : Selected op w) (sat : circuit.Sat w)
    (replay : Replay m (circuit.events w) f) : f instances = m instances := by
  apply (EffectPorts.noWrite replay instances push _ (by decide)).1
  change ((circuit.env w push).val : Int) = 0
  rw [pushGate sel sat, ite_eq_right other]; rfl

theorem writeInstance {op w m f} (pushing : instantiates op) (sel : Selected op w) (sat : circuit.Sat w)
    (replay : Replay m (circuit.events w) f) (a : Address) :
    f instances a = if a = [word w instanceDepthAfter] then some (word w (column "COL_CALL_TARGET")) else m instances a := by
  have on : EffectPorts.gate w push := by
    change ((circuit.env w push).val : Int) = 1
    rw [pushGate sel sat, ite_eq_left pushing]; rfl
  exact EffectPorts.written (cs := [instanceDepthAfter]) (v := column "COL_CALL_TARGET") replay (by decide) (by decide) on a

theorem readInstance {w m f} (sel : Selected .receiveNewResourceHandle w) (sat : circuit.Sat w)
    (replay : Replay m (circuit.events w) f) :
    m instances [word w instanceDepthBefore] = some (word w value) := by
  have off : circuit.memoryWitness w push = 0 := by
    change ((circuit.env w push).val : Int) = 0
    rw [pushGate sel sat, ite_eq_right (by decide)]; rfl
  exact (EffectPorts.noWrite replay instances push off (by decide)).2 _ _
    (EffectPorts.readEvent (cs := [instanceDepthBefore]) (v := value) (on := EffectPorts.on sel) (by decide))

private def arguments := (List.range 4).map argumentWrite

private theorem inactive {op w} (sel : Selected op w) (sat : circuit.Sat w) :
    ∀ c ∈ arguments, circuit.memoryWitness w c = 0 := by
  intro c hc
  obtain ⟨i, hi, rfl⟩ := List.mem_map.mp hc
  exact argumentOff sel sat ⟨i, List.mem_range.mp hi⟩

theorem resolverStable {op w m f} (other : op ≠ .receiveNewResourceHandle)
    (sel : Selected op w) (sat : circuit.Sat w) (replay : Replay m (circuit.events w) f) :
    f resolver = m resolver := by
  refine (EffectPorts.preserved replay resolver (bindHandle :: arguments) ?_ (by decide)).1
  intro c hc
  rcases List.mem_cons.mp hc with rfl | h
  · change ((circuit.env w bindHandle).val : Int) = 0
    rw [resolverGate sel sat, ite_eq_right other]; rfl
  · exact inactive sel sat c h

/-- The holder-local handle was unbound. Its new binding is the instance read by this row. -/
theorem bindFresh {w m f} (sel : Selected .receiveNewResourceHandle w) (sat : circuit.Sat w)
    (replay : Replay m (circuit.events w) f) :
    m resolver [word w holder, word w handle] = some 0 ∧
    f resolver = update m resolver [word w holder, word w handle] (word w value) resolver := by
  have on : EffectPorts.gate w bindHandle := by
    change ((circuit.env w bindHandle).val : Int) = 1
    rw [resolverGate sel sat, ite_eq_left rfl]; rfl
  obtain ⟨checked, out⟩ := EffectPorts.checkedWrite (id := resolver) (cs := [holder, handle])
    (v := value) (prior := some unbound) replay arguments (inactive sel sat) (by decide) (by decide) on
  change m resolver [word w holder, word w handle] = some (word w unbound) at checked
  rw [unboundZero sat] at checked
  exact ⟨checked, out⟩

theorem interfacesStable {op w m f} (other : op ≠ .enterMint) (sel : Selected op w) (sat : circuit.Sat w)
    (replay : Replay m (circuit.events w) f) : f tokenInterface = m tokenInterface := by
  apply (EffectPorts.noWrite replay tokenInterface interfaceWrite _ (by decide)).1
  change ((circuit.env w interfaceWrite).val : Int) = 0
  rw [interfaceGate sel sat, ite_eq_right other]; rfl

theorem writeInterface {w m f} (sel : Selected .enterMint w) (sat : circuit.Sat w)
    (replay : Replay m (circuit.events w) f) (a : Address) :
    f tokenInterface a = if a = [word w (column "COL_CURR_BEFORE")] then some (word w interfaceId)
      else m tokenInterface a := by
  have on : EffectPorts.gate w interfaceWrite := by
    change ((circuit.env w interfaceWrite).val : Int) = 1
    rw [interfaceGate sel sat, ite_eq_left rfl]; rfl
  rw [← mintOwner sel sat]
  exact EffectPorts.written (cs := [column "COL_EVENT_OWNER"]) (v := interfaceId) replay (by decide) (by decide) on a

end ResourceMemory
