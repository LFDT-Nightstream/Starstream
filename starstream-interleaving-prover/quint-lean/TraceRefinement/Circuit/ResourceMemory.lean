import TraceRefinement.Circuit.ResourceRows
import TraceRefinement.Circuit.EffectPorts

open StarstreamCircuit CircuitRow PGLApplication ExecutionRows ResourceRows
open ProtogaLattice.Protocols.Memory.MemoryTrace

namespace ResourceMemory

set_option maxRecDepth 8192

theorem stable {op w m f} (other : ¬pushesInstance op) (sel : Selected op w) (sat : circuit.Sat w)
    (replay : Replay m (circuit.events w) f) : f instances = m instances := by
  apply (EffectPorts.noWrite replay instances push _ (by decide)).1
  change ((circuit.env w push).val : Int) = 0
  rw [pushGate sel sat, ite_eq_right other]; rfl

theorem writeInstance {op w m f} (pushing : pushesInstance op) (sel : Selected op w) (sat : circuit.Sat w)
    (replay : Replay m (circuit.events w) f) (a : Address) :
    f instances a = if a = [word w instanceDepthAfter] then some (word w (column "COL_CALL_TARGET")) else m instances a := by
  have on : EffectPorts.gate w push := by
    change ((circuit.env w push).val : Int) = 1
    rw [pushGate sel sat, ite_eq_left pushing]; rfl
  exact EffectPorts.written (cs := [instanceDepthAfter]) (v := column "COL_CALL_TARGET") replay (by decide) (by decide) on a

private theorem pushOff {op w} (other : ¬pushesInstance op) (sel : Selected op w)
    (sat : circuit.Sat w) : circuit.memoryWitness w push = 0 := by
  change ((circuit.env w push).val : Int) = 0
  rw [pushGate sel sat, ite_eq_right other]; rfl

private theorem popOff {op w} (other : ¬pops op) (sel : Selected op w)
    (sat : circuit.Sat w) : circuit.memoryWitness w pop = 0 := by
  change ((circuit.env w pop).val : Int) = 0
  rw [popGate sel sat, ite_eq_right other]; rfl

theorem activeStable {op w m f} (noPush : ¬pushesInstance op) (noPop : ¬pops op)
    (sel : Selected op w) (sat : circuit.Sat w) (replay : Replay m (circuit.events w) f) :
    f activeInstances = m activeInstances := by
  apply (EffectPorts.preserved replay activeInstances [push, pop] _ (by decide)).1
  simp [pushOff noPush sel sat, popOff noPop sel sat]

/-- The checked write requires an idle callee, including through an alias. -/
theorem activate {op w m f} (pushing : pushesInstance op) (sel : Selected op w)
    (sat : circuit.Sat w) (replay : Replay m (circuit.events w) f) :
    m activeInstances [word w callTarget] = some 0 ∧
    f activeInstances = update m activeInstances [word w callTarget] 1 activeInstances := by
  have other : ¬pops op := by cases op <;> first | exact absurd pushing (by decide) | decide
  have on : EffectPorts.gate w push := by
    change ((circuit.env w push).val : Int) = 1
    rw [pushGate sel sat, ite_eq_left pushing]; rfl
  obtain ⟨checked, out⟩ := EffectPorts.checkedWrite (id := activeInstances) (cs := [callTarget])
    (v := push) (prior := some pop) replay [pop] (by simp [popOff other sel sat]) (by decide) (by decide) on
  change m activeInstances [word w callTarget] = some (word w pop) at checked
  rw [show word w pop = 0 from popOff other sel sat] at checked
  rw [show word w push = 1 from on] at out
  exact ⟨checked, out⟩

/-- Both receive opcodes release exactly the instance read from the top slot. -/
theorem release {op w m f} (receives : pops op) (sel : Selected op w)
    (sat : circuit.Sat w) (replay : Replay m (circuit.events w) f) :
    m instances [word w instanceDepthBefore] = some (word w value) ∧
    f activeInstances = update m activeInstances [word w value] 0 activeInstances := by
  have other : ¬pushesInstance op := by rcases receives with rfl | rfl <;> decide
  have off := pushOff other sel sat
  have on : EffectPorts.gate w pop := by
    change ((circuit.env w pop).val : Int) = 1
    rw [popGate sel sat, ite_eq_left receives]; rfl
  have out := (EffectPorts.checkedWrite (id := activeInstances) (cs := [value])
    (v := push) (prior := some pop) replay [push] (by simp [off]) (by decide) (by decide) on).2
  rw [show word w push = 0 from off] at out
  exact ⟨(EffectPorts.noWrite replay instances push off (by decide)).2 _ _
    (EffectPorts.readEvent (cs := [instanceDepthBefore]) (v := value) (by decide) on), out⟩

private def arguments := (List.range resourceSlots).map argumentWrite

private theorem inactive {op w} (empty : op ≠ .enterCall) (sel : Selected op w) (sat : circuit.Sat w) :
    ∀ c ∈ arguments, circuit.memoryWitness w c = 0 := by
  intro c hc
  obtain ⟨i, hi, rfl⟩ := List.mem_map.mp hc
  exact argumentOff empty sel sat ⟨i, List.mem_range.mp hi⟩

private theorem resolverUnwritten {op w m f} (other : ¬binds op) (empty : op ≠ .enterCall)
    (sel : Selected op w) (sat : circuit.Sat w) (replay : Replay m (circuit.events w) f) :
    f resolver = m resolver ∧ ∀ a v, Event.read resolver a v ∈ circuit.events w → m resolver a = some v := by
  refine EffectPorts.preserved replay resolver (bindHandle :: arguments) ?_ (by decide)
  intro c hc
  rcases List.mem_cons.mp hc with rfl | h
  · change ((circuit.env w bindHandle).val : Int) = 0
    rw [resolverGate sel sat, ite_eq_right other]; rfl
  · exact inactive empty sel sat c h

theorem resolverStable {op w m f} (other : ¬binds op) (empty : op ≠ .enterCall)
    (sel : Selected op w) (sat : circuit.Sat w) (replay : Replay m (circuit.events w) f) :
    f resolver = m resolver := (resolverUnwritten other empty sel sat replay).1

/-- Active argument ports read in the calling coordinator's handle namespace. -/
theorem argumentRead {w m f} (sel : Selected .callCoordinator w) (sat : circuit.Sat w)
    (replay : Replay m (circuit.events w) f) (i : Fin resourceSlots)
    (on : EffectPorts.gate w (column "COL_CALL_HANDLE_READ" i)) :
    m resolver [word w (column "COL_CURR_BEFORE"), word w (column "COL_CALL_HANDLE" i)] =
      some (word w (resourceId i)) := by
  have reads := (resolverUnwritten (by decide) (by intro h; cases h) sel sat replay).2
  exact reads _ _ (EffectPorts.readEvent (cs := [column "COL_CURR_BEFORE", column "COL_CALL_HANDLE" i])
    (v := resourceId i) (by fin_cases i <;> decide) on)

theorem methodTarget {op w m f} (which : op = .hasMethod ∨ op = .callMethod)
    (sel : Selected op w) (sat : circuit.Sat w)
    (replay : Replay m (circuit.events w) f) :
    m resolver [word w holder, word w handle] = some (word w value) := by
  have reads := (resolverUnwritten (by rcases which with rfl | rfl <;> decide)
    (by intro h; subst op; cases which <;> contradiction) sel sat replay).2
  have on : EffectPorts.gate w primaryRead := by
    change ((circuit.env w primaryRead).val : Int) = 1
    rw [primaryReadOn (Or.inr which) sel sat]; rfl
  exact reads _ _ (EffectPorts.readEvent (cs := [holder, handle]) (v := value) (by decide) on)

/-- Both handles resolve in the caller's incoming memory. -/
theorem attachReads {w m f} (sel : Selected .attach w) (sat : circuit.Sat w)
    (replay : Replay m (circuit.events w) f) :
    m resolver [word w holder, word w handle] = some (word w value) ∧
    m resolver [word w holder, word w secondHandle] = some (word w secondValue) := by
  have reads := (resolverUnwritten (by decide) (by intro h; cases h) sel sat replay).2
  have on : EffectPorts.gate w primaryRead := by
    change ((circuit.env w primaryRead).val : Int) = 1
    rw [primaryReadOn (by decide) sel sat]; rfl
  have second : EffectPorts.gate w secondRead := by
    change ((circuit.env w secondRead).val : Int) = 1
    rw [secondReadOn (by decide) sel sat]; rfl
  exact ⟨reads _ _ (EffectPorts.readEvent (cs := [holder, handle]) (v := value) (by decide) on),
    reads _ _ (EffectPorts.readEvent (cs := [holder, secondHandle]) (v := secondValue) (by decide) second)⟩

/-- Among the supported rows, only Attach writes the token owner table. -/
theorem ownersStable {op w m f} (other : op ≠ .attach) (sel : Selected op w)
    (replay : Replay m (circuit.events w) f) : f tokenOwners = m tokenOwners :=
  (EffectPorts.noWrite replay tokenOwners Opcode.attach.selector
    (EffectPorts.off sel (Ne.symm other)) (by decide)).1

/-- Only a detached token can be claimed. The checked write records the destination's ID. -/
theorem claim {w m f} (sel : Selected .attach w) (sat : circuit.Sat w)
    (replay : Replay m (circuit.events w) f) :
    m tokenOwners [word w callTarget] = some 0 ∧
    f tokenOwners = update m tokenOwners [word w callTarget] (word w secondValue) tokenOwners := by
  obtain ⟨checked, out⟩ := EffectPorts.checkedWrite (id := tokenOwners) (cs := [callTarget])
    (v := secondValue) (prior := some unbound) replay [] (by simp) (by decide) (by decide) (EffectPorts.on sel)
  change m tokenOwners [word w callTarget] = some (word w unbound) at checked
  rw [unboundZero sat] at checked
  exact ⟨checked, out⟩

/-- The holder-local handle was unbound. The active write binds it to the resolved value. -/
theorem bindFresh {op w m f} (binding : binds op) (sel : Selected op w) (sat : circuit.Sat w)
    (replay : Replay m (circuit.events w) f) :
    m resolver [word w holder, word w handle] = some 0 ∧
    f resolver = update m resolver [word w holder, word w handle] (word w value) resolver := by
  have on : EffectPorts.gate w bindHandle := by
    change ((circuit.env w bindHandle).val : Int) = 1
    rw [resolverGate sel sat, ite_eq_left binding]; rfl
  obtain ⟨checked, out⟩ := EffectPorts.checkedWrite (id := resolver) (cs := [holder, handle])
    (v := value) (prior := some unbound) replay arguments (inactive (by intro h; subst op; exact absurd binding (by decide)) sel sat) (by decide) (by decide) on
  change m resolver [word w holder, word w handle] = some (word w unbound) at checked
  rw [unboundZero sat] at checked
  exact ⟨checked, out⟩

/-- The result write is at a distinct address, so the source read witnesses the incoming binding. -/
theorem upcastSource {w m f} (sel : Selected .upcast w) (sat : circuit.Sat w)
    (replay : Replay m (circuit.events w) f) :
    m resolver [word w holder, word w secondHandle] = some (word w secondValue) := by
  have on : EffectPorts.gate w secondRead := by
    change ((circuit.env w secondRead).val : Int) = 1
    rw [secondReadOn (by decide) sel sat]; rfl
  have only := EffectPorts.onlyWrite (id := resolver) (cs := [holder, handle]) (v := value)
    (g := bindHandle) (prior := some unbound) arguments (inactive (by intro h; cases h) sel sat) (by decide)
  apply EffectPorts.readOther replay only
  · simpa using upcastDistinct sel sat
  · exact EffectPorts.readEvent (cs := [holder, secondHandle]) (by decide) on

theorem tokenTypesStable {op w m f} (other : op ≠ .enterMint ∧ op ≠ .setStorage) (sel : Selected op w) (sat : circuit.Sat w)
    (replay : Replay m (circuit.events w) f) : f tokenTypeIds = m tokenTypeIds := by
  apply (EffectPorts.noWrite replay tokenTypeIds tokenTypeWrite _ (by decide)).1
  change ((circuit.env w tokenTypeWrite).val : Int) = 0
  rw [tokenTypeGate sel sat, ite_eq_right other.1, (loadsOff sel sat other.2).2, add_zero]; rfl

private theorem readTypeAtOwner {op w m f} (which : op = .enterAttach ∨ op = .getTokenStorage)
    (sel : Selected op w) (sat : circuit.Sat w)
    (replay : Replay m (circuit.events w) f) :
    m tokenTypeIds [word w (column "COL_EVENT_OWNER")] = some (word w tokenTypeId) := by
  rcases which with rfl | rfl <;> (
    have off : circuit.memoryWitness w tokenTypeWrite = 0 := by
      change ((circuit.env w tokenTypeWrite).val : Int) = 0
      rw [tokenTypeGate sel sat, ite_eq_right (by decide), (loadsOff sel sat (by decide)).2, add_zero]; rfl
    exact (EffectPorts.noWrite replay tokenTypeIds tokenTypeWrite off (by decide)).2 _ _
      (EffectPorts.readEvent (cs := [column "COL_EVENT_OWNER"]) (v := tokenTypeId) (on := EffectPorts.on sel) (by decide)))

theorem readTokenType {w m f} (sel : Selected .enterAttach w) (sat : circuit.Sat w)
    (replay : Replay m (circuit.events w) f) :
    m tokenTypeIds [word w (column "COL_CURR_BEFORE")] = some (word w tokenTypeId) := by
  rw [← (enterAttachBinding sel sat).2.2]
  exact readTypeAtOwner (.inl rfl) sel sat replay

/-- Both output reads use the same packed token ID. -/
theorem outputToken {w m f} (sel : Selected .getTokenStorage w) (sat : circuit.Sat w)
    (replay : Replay m (circuit.events w) f) :
    m tokenTypeIds [word w (column "COL_EVENT_OWNER")] = some (word w tokenTypeId) ∧
    m tokenOwners [word w (column "COL_EVENT_OWNER")] = some (word w outputTokenOwner) :=
  ⟨readTypeAtOwner (.inr rfl) sel sat replay,
    (EffectPorts.noWrite replay tokenOwners Opcode.attach.selector
      (EffectPorts.off sel (by decide)) (by decide)).2 _ _
        (EffectPorts.readEvent (cs := [column "COL_EVENT_OWNER"]) (v := outputTokenOwner)
          (on := EffectPorts.on sel) (by decide))⟩

theorem writeTokenType {w m f} (on : EffectPorts.gate w tokenTypeWrite)
    (replay : Replay m (circuit.events w) f) (a : Address) :
    f tokenTypeIds a = if a = [word w (column "COL_EVENT_OWNER")] then some (word w tokenTypeId)
      else m tokenTypeIds a := by
  exact EffectPorts.written (cs := [column "COL_EVENT_OWNER"]) (v := tokenTypeId) replay (by decide) (by decide) on a

end ResourceMemory
