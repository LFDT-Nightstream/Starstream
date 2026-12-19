import TraceRefinement.Circuit.ResourceMemory

open StarstreamCircuit CircuitRow ExecutionRows ResourceRows
open ProtogaLattice.Protocols.Memory.MemoryTrace

namespace ResourceMemory

set_option maxRecDepth 8192

private def writes (id : Nat) : Event → Bool
  | .read .. => false
  | .write m .. => m == id

/-- Project replay to one memory's writes, retaining order and prior-value checks. -/
private theorem project {m es f} (replay : Replay m es f) (id : Nat)
    {start : MemoryState} (eq : start id = m id) :
    ∃ stop, Replay start (es.filter (writes id)) stop ∧ stop id = f id := by
  induction replay generalizing start with
  | nil => exact ⟨_, .nil _, eq⟩
  | @cons m mid f e es step tail ih =>
    cases step with
    | read => exact ih eq
    | @write memory addr v prior checked =>
      by_cases same : memory = id
      · subst memory
        have check : priorMatches start id addr prior := by
          cases prior <;> simp_all only [priorMatches]
        obtain ⟨stop, run, final⟩ := ih (start := update start id addr v) (by funext a; simp [update, eq])
        simp only [List.filter_cons, writes, beq_self_eq_true, ↓reduceIte]
        exact ⟨stop, .cons (.write check) run, final⟩
      · simp only [List.filter_cons, writes, beq_iff_eq, same, ↓reduceIte]
        exact ih (start := start) (by funext a; simp [update, Ne.symm same, eq])

private def writePorts (id : Nat) (cat : List MemorySpec) :=
  cat.flatMap fun m => if m.memoryId = id then m.ports.filter fun p =>
    match p.portKind with | .write _ => true | .read => false
  else []

private def emit (id : Nat) (w : Witness ProtogaLattice.Params.v1Modulus) (p : PortSpec) :=
  match portEvent id w p with | some e => [e] | none => []

private theorem filterWrites (id : Nat) (w : Witness ProtogaLattice.Params.v1Modulus) (cat : List MemorySpec) :
    (eventsForRow cat w).filter (writes id) = (writePorts id cat).flatMap (emit id w) := by
  have ports (mid : Nat) (ps : List PortSpec) :
      (ps.flatMap (emit mid w)).filter (writes id) =
        (if mid = id then ps.filter (fun p => match p.portKind with | .write _ => true | .read => false)
         else []).flatMap (emit id w) := by
    induction ps with
    | nil => simp
    | cons p ps ih =>
      rw [List.flatMap_cons, List.filter_append, ih]
      by_cases h : mid = id <;> cases hk : p.portKind <;> by_cases on : active w p.activation <;>
        simp [emit, portEvent, hk, h, on, writes]
  induction cat with
  | nil => rfl
  | cons m ms ih =>
    change ((m.ports.flatMap (emit m.memoryId w) ++ eventsForRow ms w).filter _) = _
    rw [List.filter_append, ports, ih]
    simp only [writePorts, List.flatMap_cons, List.flatMap_append]

private def slotPort (i : Fin resourceSlots) := EffectPorts.writePort
  [column "COL_CURR_BEFORE", column "COL_CALL_HANDLE" i] (resourceId i) (argumentWrite i) (some unbound)

def slotWrite (w : circuit.Assignment) (i : Fin resourceSlots) : List Event :=
  if circuit.memoryWitness w (argumentWrite i) = 1 then
    [.write resolver [word w (column "COL_CURR_BEFORE"), word w (column "COL_CALL_HANDLE" i)]
      (word w (resourceId i)) (some 0)]
  else []

/-- On entry the resolver receives just the active argument writes, each checked against zero. -/
theorem entryWrites {w m f} (sel : Selected .enterCall w) (sat : circuit.Sat w)
    (replay : Replay m (circuit.events w) f) :
    ∃ stop, Replay m ((List.finRange resourceSlots).flatMap (slotWrite w)) stop ∧ stop resolver = f resolver := by
  have ports : writePorts resolver circuit.catalog =
      EffectPorts.writePort [holder, handle] value bindHandle (some unbound) ::
        (List.finRange resourceSlots).map slotPort := by rfl
  have off : circuit.memoryWitness w bindHandle = 0 := by
    change ((circuit.env w bindHandle).val : Int) = 0
    rw [resolverGate sel sat, ite_eq_right (by decide)]; rfl
  have zero : circuit.memoryWitness w unbound = 0 := unboundZero sat
  have slot : (fun i => emit resolver (circuit.memoryWitness w) (slotPort i)) = slotWrite w := by
    funext i
    by_cases on : circuit.memoryWitness w (argumentWrite i) = 1 <;>
      simp [emit, slotPort, EffectPorts.writePort, portEvent, active, zero, slotWrite, on]
    exact ⟨⟨rfl, rfl⟩, rfl⟩
  obtain ⟨stop, run, eq⟩ := project replay resolver (start := m) rfl
  change Replay m ((eventsForRow circuit.catalog (circuit.memoryWitness w)).filter _) stop at run
  rw [filterWrites, ports, List.flatMap_cons, List.flatMap_map, slot] at run
  exact ⟨stop, by simpa [emit, EffectPorts.writePort, portEvent, active, off] using run, eq⟩

end ResourceMemory
