import TraceRefinement.Circuit.BoundaryReplay
import TraceRefinement.Circuit.EffectPorts

open StarstreamCircuit CircuitRow NightstreamFPrime.Application NightstreamFPrime.Spec
open NightstreamFPrime.Spec.Nebula.MemoryTrace ExecutionRows

namespace EffectMemory

set_option maxRecDepth 8192

private def scopeFields : List (Nat × Nat × Nat) :=
  [(ScopeMemory.parent, column "COL_EFFECT_HEAD_BEFORE", column "COL_EFFECT_HEAD_AFTER"),
   (ScopeMemory.owner, column "COL_CURR_BEFORE", column "COL_CALL_TARGET"),
   (ScopeMemory.frameId, column "COL_EFFECT_FRAME_ID", column "COL_EFFECT_FRAME_ID")]

private def push := Opcode.pushEffectHandlerFrame.selector
private def enterHandler := Opcode.enterEffectHandler.selector
private def readParent := column "COL_EFFECT_SCOPE_READ"
private def arenaAfter := column "COL_EFFECT_ARENA_LEN_AFTER"
private def head := column "COL_EFFECT_HEAD_BEFORE"
private def indexCol := column "COL_METHOD_INDEX"
private def registered := column "COL_EFFECT_REGISTERED"

private def scope (i : Fin 3) : MemorySpec :=
  let (id, written, read) := scopeFields[i.val]!
  ⟨id, .ram, [⟨[arenaAfter], written, .write none, .when push⟩,
    ⟨[head], read, .read, .when (if i = 0 then readParent else enterHandler)⟩]⟩

private def registrations : MemorySpec := ⟨ScopeMemory.registered, .ram,
  [⟨[head,indexCol], registered, .write none, .when Opcode.addEffectHandler.selector⟩,
   ⟨[head,indexCol], registered, .read, .when enterHandler⟩,
   ⟨[head,indexCol], registered, .read, .when Opcode.skipEffectHandler.selector⟩]⟩

private theorem scopeCatalog (i : Fin 3) :
    circuit.catalog.filter (fun m => m.memoryId == (scope i).memoryId) = [scope i] := by
  fin_cases i <;> rfl

private theorem registrationCatalog :
    circuit.catalog.filter (fun m => m.memoryId == ScopeMemory.registered) = [registrations] := rfl

private theorem gateOn {op w} (sel : Selected op w) :
    circuit.memoryWitness w op.selector = 1 := by
  change ((circuit.env w op.selector).val : Int) = 1
  rw [sel.active]
  rfl

/-- Every arena field is written at the fresh encoded head on push. -/
theorem pushWrites {w m f} (sel : Selected .pushEffectHandlerFrame w)
    (replay : Replay m (circuit.events w) f) (i : Fin 3) (a : Address) :
    f scopeFields[i.val]!.1 a = if a = [word w arenaAfter] then some (word w scopeFields[i.val]!.2.1)
                       else m scopeFields[i.val]!.1 a := by
  have h := ReplayFrame.replayCell replay (scope i).memoryId a
  change _ = (eventsForRow circuit.catalog _).foldl _ _ at h
  rw [ReplayFrame.foldCatalog, scopeCatalog] at h
  have on : circuit.memoryWitness w push = 1 := gateOn sel
  by_cases addr : a = [word w arenaAfter] <;>
    by_cases read : circuit.memoryWitness w (if i = 0 then readParent else enterHandler) = 1 <;>
    simp [word] at addr <;>
    simp [Description.memoryWitness] at read on <;>
    simpa [eventsForRow, scope, List.flatMap_cons, List.flatMap_nil, List.append_nil, portEvent,
    active, on, beq_self_eq_true, ite_true, List.map_cons, List.map_nil, Description.memoryWitness, addr, read, ReplayFrame.cellAfter, word] using h


/-- Registering an effect sets exactly the addressed (head, method index) cell. -/
theorem addWrites {w m f} (sel : Selected .addEffectHandler w) (sat : circuit.Sat w)
    (replay : Replay m (circuit.events w) f) (a : Address) :
    f ScopeMemory.registered a = if a = [word w head, word w indexCol] then some 1 else m ScopeMemory.registered a := by
  have h := ReplayFrame.replayCell replay ScopeMemory.registered a
  change _ = (eventsForRow circuit.catalog _).foldl _ _ at h
  rw [ReplayFrame.foldCatalog, registrationCatalog] at h
  have on := gateOn sel
  have value : circuit.memoryWitness w registered = 1 := by
    change ((circuit.env w (column "COL_EFFECT_REGISTERED")).val : Int) = 1
    rw [(addScope sel sat).2.1]
    rfl
  by_cases addr : a = [word w head, word w indexCol] <;>
    by_cases enterOn : circuit.memoryWitness w enterHandler = 1 <;>
    by_cases skipOn : circuit.memoryWitness w Opcode.skipEffectHandler.selector = 1 <;>
    simp only [word] at addr <;>
    simp only [Description.memoryWitness] at enterOn skipOn on value <;>
    simpa [eventsForRow, registrations, List.flatMap_cons, List.flatMap_nil, List.append_nil,
    portEvent, active, on, value, beq_self_eq_true, ite_true, List.map_cons, List.map_nil, Description.memoryWitness, addr, enterOn, skipOn, ReplayFrame.cellAfter, word] using h


theorem metadataStable {op w m f} (other : op ≠ .pushEffectHandlerFrame) (sel : Selected op w)
    (replay : Replay m (circuit.events w) f) : f ScopeMemory.owner = m ScopeMemory.owner ∧ f ScopeMemory.frameId = m ScopeMemory.frameId := by
  have off := EffectPorts.off sel (Ne.symm other)
  exact ⟨(EffectPorts.noWrite replay ScopeMemory.owner push off (by decide)).1, (EffectPorts.noWrite replay ScopeMemory.frameId push off (by decide)).1⟩

theorem registrationsStable {op w m f} (other : op ≠ .addEffectHandler) (sel : Selected op w)
    (replay : Replay m (circuit.events w) f) : f ScopeMemory.registered = m ScopeMemory.registered :=
  (EffectPorts.noWrite replay ScopeMemory.registered Opcode.addEffectHandler.selector (EffectPorts.off sel (Ne.symm other)) (by decide)).1

theorem searchReads {op w m f} (which : op = .skipEffectHandler ∨ op = .enterEffectHandler)
    (sel : Selected op w) (sat : circuit.Sat w) (replay : Replay m (circuit.events w) f) :
    m ScopeMemory.parent [word w head] = some (word w (column "COL_EFFECT_HEAD_AFTER")) ∧
    m ScopeMemory.registered [word w head, word w indexCol] = some (if op = .enterEffectHandler then 1 else 0) := by
  have pushOff : circuit.memoryWitness w push = 0 := EffectPorts.off sel (by rcases which with rfl | rfl <;> decide)
  have addOff : circuit.memoryWitness w Opcode.addEffectHandler.selector = 0 :=
    EffectPorts.off sel (by rcases which with rfl | rfl <;> decide)
  constructor
  · have on : EffectPorts.gate w readParent := by
      rcases which with rfl | rfl
      · exact congrArg (fun x : F => (x.val : Int)) (skipScope sel sat).2.1
      · exact congrArg (fun x : F => (x.val : Int)) (enterScope sel sat).2.1
    exact (EffectPorts.noWrite replay ScopeMemory.parent push pushOff (by decide)).2 _ _
      (EffectPorts.readEvent (by decide : EffectPorts.hasRead ScopeMemory.parent [head] (column "COL_EFFECT_HEAD_AFTER") readParent = true) on)
  · have read := (EffectPorts.noWrite replay ScopeMemory.registered _ addOff (by decide)).2
    rcases which with rfl | rfl
    · have h := read _ _ (EffectPorts.readEvent (by decide : EffectPorts.hasRead ScopeMemory.registered [head,indexCol] registered Opcode.skipEffectHandler.selector = true) (EffectPorts.on sel))
      simpa [word, registered, (skipScope sel sat).1] using h
    · have h := read _ _ (EffectPorts.readEvent (by decide : EffectPorts.hasRead ScopeMemory.registered [head,indexCol] registered enterHandler = true) (EffectPorts.on sel))
      simpa [word, registered, (enterScope sel sat).1, fieldModulus] using h

theorem enterReads {w m f} (sel : Selected .enterEffectHandler w) (replay : Replay m (circuit.events w) f) :
    m ScopeMemory.owner [word w head] = some (word w (column "COL_CALL_TARGET")) ∧
    m ScopeMemory.frameId [word w head] = some (word w (column "COL_EFFECT_FRAME_ID")) := by
  have off : circuit.memoryWitness w push = 0 := EffectPorts.off sel (by decide : Opcode.pushEffectHandlerFrame ≠ .enterEffectHandler)
  constructor
  · exact (EffectPorts.noWrite replay ScopeMemory.owner push off (by decide)).2 _ _
      (EffectPorts.readEvent (by decide : EffectPorts.hasRead ScopeMemory.owner [head] (column "COL_CALL_TARGET") enterHandler = true) (EffectPorts.on sel))
  · exact (EffectPorts.noWrite replay ScopeMemory.frameId push off (by decide)).2 _ _
      (EffectPorts.readEvent (by decide : EffectPorts.hasRead ScopeMemory.frameId [head] (column "COL_EFFECT_FRAME_ID") enterHandler = true) (EffectPorts.on sel))

end EffectMemory
