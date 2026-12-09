import TraceRefinement.Circuit.ExecutionRows
import TraceRefinement.Circuit.ReplayFrame

open StarstreamCircuit CircuitRow NightstreamFPrime.Application
open NightstreamFPrime.Spec.Nebula.MemoryTrace ExecutionRows

namespace EffectPorts

set_option maxRecDepth 8192

def gate (w : circuit.Assignment) (c : Nat) := circuit.memoryWitness w c = 1

theorem on {op w} (sel : Selected op w) : gate w op.selector := by
  change ((circuit.env w op.selector).val : Int) = 1
  rw [sel.active]; rfl

theorem off {op other w} (sel : Selected op w) (different : other ≠ op) :
    circuit.memoryWitness w other.selector = 0 := by
  have ne : other.selector ≠ op.selector := by
    intro eq
    have inj : ∀ a b : Opcode, a.selector = b.selector → a = b := by
      intro a b; cases a <;> cases b <;> decide
    exact different (inj _ _ eq)
  have val := sel other.selector (by cases other <;> decide)
  change ((circuit.env w other.selector).val : Int) = 0
  rw [val]; simp [ne]

def hasRead (id : Nat) (cs : List Nat) (v g : Nat) := circuit.catalog.any fun m =>
  m.memoryId == id && m.ports.any fun p => match p.portKind, p.activation with
    | .read, .when c => p.addressColumns == cs && p.valueColumn == v && c == g
    | _, _ => false

theorem readEvent {w id cs v g} (port : hasRead id cs v g = true) (on : gate w g) :
    Event.read id (cs.map (word w)) (word w v) ∈ circuit.events w := by
  obtain ⟨m, hm, hp⟩ := List.any_eq_true.mp port
  simp only [Bool.and_eq_true, beq_iff_eq, List.any_eq_true] at hp
  obtain ⟨mid, p, mem, matchPort⟩ := hp
  cases hk : p.portKind <;> cases ha : p.activation <;> simp [hk, ha] at matchPort
  obtain ⟨⟨addr, val⟩, gateEq⟩ := matchPort
  apply List.mem_flatMap.mpr
  refine ⟨m, hm, List.mem_flatMap.mpr ⟨p, mem, ?_⟩⟩
  have gOn : circuit.memoryWitness w g = 1 := on
  simp only [portEvent, active, hk, ha, gateEq, gOn, beq_self_eq_true, ite_true, mid, addr, val]
  exact List.mem_cons_self


theorem preserved {w m f} (replay : Replay m (circuit.events w) f) (id : Nat) (quiet : List Nat)
    (inactive : ∀ c ∈ quiet, circuit.memoryWitness w c = 0)
    (ports : ∀ mem ∈ circuit.catalog, mem.memoryId = id → ∀ p ∈ mem.ports, ReplayFrame.quiet quiet p = true) :
    f id = m id ∧ ∀ a v, Event.read id a v ∈ circuit.events w → m id a = some v :=
  ReplayFrame.unwritten replay (ReplayFrame.rowKeeps id w quiet inactive ports)

theorem noWrite {w m f} (replay : Replay m (circuit.events w) f) (id c : Nat)
    (inactive : circuit.memoryWitness w c = 0)
    (ports : ∀ mem ∈ circuit.catalog, mem.memoryId = id → ∀ p ∈ mem.ports, ReplayFrame.quiet [c] p = true) :
    f id = m id ∧ ∀ a v, Event.read id a v ∈ circuit.events w → m id a = some v :=
  preserved replay id [c] (by intro _ hc; rwa [List.mem_singleton.mp hc]) ports

end EffectPorts
