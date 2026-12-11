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

/-- Memory `id` is written only through the port `(cs, v)` gated by `g`. -/
def soleWriter (id : Nat) (cs : List Nat) (v g : Nat) : Bool := circuit.catalog.all fun m =>
  m.memoryId != id || m.ports.all fun p => match p.portKind, p.activation with
    | .read, _ => true
    | .write none, .when c => c == g && p.addressColumns == cs && p.valueColumn == v
    | _, _ => false

def hasWrite (id : Nat) (cs : List Nat) (v g : Nat) : Bool := circuit.catalog.any fun m =>
  m.memoryId == id && m.ports.any fun p => match p.portKind, p.activation with
    | .write none, .when c => c == g && p.addressColumns == cs && p.valueColumn == v
    | _, _ => false

private theorem foldSole {id : Nat} {a addr : Address} {x : Int} (es : List Event)
    (benign : ∀ e ∈ es, ReplayFrame.Keeps id e ∨ e = .write id addr x none) (v : Option Int) :
    (a ≠ addr → es.foldl (ReplayFrame.cellAfter id a) v = v) ∧
    (a = addr → es.foldl (ReplayFrame.cellAfter id a) (some x) = some x) ∧
    (a = addr → Event.write id addr x none ∈ es → es.foldl (ReplayFrame.cellAfter id a) v = some x) := by
  induction es generalizing v with
  | nil => simp
  | cons e es ih =>
    have tail := fun v => ih (fun z hz => benign z (List.mem_cons_of_mem _ hz)) v
    have step : ReplayFrame.cellAfter id a v e = v ∨
        (e = .write id addr x none ∧ a = addr ∧ ReplayFrame.cellAfter id a v e = some x) := by
      rcases benign e List.mem_cons_self with keeps | rfl
      · left
        cases e with
        | read => rfl
        | write m' _ _ _ => simp [ReplayFrame.Keeps] at keeps; simp [ReplayFrame.cellAfter, Ne.symm keeps]
      · by_cases same : a = addr
        · right; exact ⟨rfl, same, by simp [ReplayFrame.cellAfter, same]⟩
        · left; simp [ReplayFrame.cellAfter, same]
    have keepSome : a = addr → ReplayFrame.cellAfter id a (some x) e = some x := by
      intro same
      rcases benign e List.mem_cons_self with keeps | rfl
      · cases e with
        | read => rfl
        | write m' _ _ _ => simp [ReplayFrame.Keeps] at keeps; simp [ReplayFrame.cellAfter, Ne.symm keeps]
      · simp [ReplayFrame.cellAfter, same]
    refine ⟨?_, ?_, ?_⟩
    · intro other
      rcases step with h | ⟨_, same, _⟩
      · rw [List.foldl_cons, h]; exact (tail v).1 other
      · exact absurd same other
    · intro same
      rw [List.foldl_cons, keepSome same]; exact (tail none).2.1 same
    · intro same member
      rw [List.foldl_cons]
      rcases List.mem_cons.mp member with eq | rest
      · have stored : ReplayFrame.cellAfter id a v e = some x := by
          rw [← eq]; simp [ReplayFrame.cellAfter, same]
        rw [stored]; exact (tail none).2.1 same
      · rcases step with h | ⟨_, _, h⟩
        · rw [h]; exact (tail v).2.2 same rest
        · rw [h]; exact (tail none).2.1 same

/-- An active sole writer stores its value at its address and leaves every other cell. -/
theorem written {w m f id cs v g} (replay : Replay m (circuit.events w) f)
    (sole : soleWriter id cs v g = true) (has : hasWrite id cs v g = true) (on : gate w g) (a : Address) :
    f id a = if a = cs.map (word w) then some (word w v) else m id a := by
  rw [ReplayFrame.replayCell replay id a]
  have benign : ∀ e ∈ circuit.events w, ReplayFrame.Keeps id e ∨
      e = .write id (cs.map (word w)) (word w v) none := by
    intro e he
    obtain ⟨mem, hm, he⟩ := List.mem_flatMap.mp he
    obtain ⟨p, hp, he⟩ := List.mem_flatMap.mp he
    have port := List.all_eq_true.mp sole mem hm
    by_cases act : active (circuit.memoryWitness w) p.activation
    · by_cases same : mem.memoryId = id
      · simp only [same, bne_self_eq_false, Bool.false_or] at port
        have shape := List.all_eq_true.mp port p hp
        cases hk : p.portKind with
        | read => simp [portEvent, act, hk] at he; subst e; left; trivial
        | write prior =>
          cases prior with
          | some _ => simp [hk] at shape
          | none =>
            cases ha : p.activation with
            | always => simp [hk, ha] at shape
            | «unless» c => simp [hk, ha] at shape
            | when c =>
              simp [hk, ha] at shape
              obtain ⟨⟨_, addr⟩, val⟩ := shape
              simp [portEvent, act, hk, same, addr, val] at he
              subst e; right; rfl
      · cases hk : p.portKind with
        | read => simp [portEvent, act, hk] at he; subst e; left; trivial
        | write prior => simp [portEvent, act, hk] at he; subst e; left; exact same
    · simp [portEvent, act] at he
  have member : Event.write id (cs.map (word w)) (word w v) none ∈ circuit.events w := by
    obtain ⟨mem, hm, hp⟩ := List.any_eq_true.mp has
    simp only [Bool.and_eq_true, beq_iff_eq, List.any_eq_true] at hp
    obtain ⟨mid, p, pm, shape⟩ := hp
    cases hk : p.portKind with
    | read => simp [hk] at shape
    | write prior =>
      cases prior with
      | some _ => simp [hk] at shape
      | none =>
        cases ha : p.activation with
        | always => simp [hk, ha] at shape
        | «unless» c => simp [hk, ha] at shape
        | when c =>
          simp [hk, ha] at shape
          obtain ⟨⟨gateEq, addr⟩, val⟩ := shape
          apply List.mem_flatMap.mpr
          refine ⟨mem, hm, List.mem_flatMap.mpr ⟨p, pm, ?_⟩⟩
          have gOn : circuit.memoryWitness w g = 1 := on
          simp only [portEvent, active, hk, ha, gateEq, gOn, beq_self_eq_true, ite_true, mid, addr, val]
          exact List.mem_cons_self
  have fold := foldSole (a := a) (circuit.events w) benign (m id a)
  by_cases same : a = cs.map (word w)
  · simp only [same, ↓reduceIte]
    exact same ▸ fold.2.2 same member
  · simp only [same, ↓reduceIte]
    exact fold.1 same

end EffectPorts
