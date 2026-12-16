import TraceRefinement.Circuit.ExecutionRows
import TraceRefinement.Circuit.ReplayFrame

open StarstreamCircuit CircuitRow PGLApplication
open ProtogaLattice.Protocols.Memory.MemoryTrace ExecutionRows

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

/-- Replay through one active write port. A checked prior value describes the initial
cell, since no other port writes this memory. -/
private theorem replayWrite {id addr v prior m es f} (replay : Replay m es f)
    (only : ∀ e ∈ es, ReplayFrame.Keeps id e ∨ e = .write id addr v prior)
    (member : Event.write id addr v prior ∈ es) :
    priorMatches m id addr prior ∧ f id = update m id addr v id := by
  induction replay with
  | nil => cases member
  | @cons m mid f e es step tail ih =>
    have rest := fun x hx => only x (List.mem_cons_of_mem _ hx)
    by_cases hit : e = .write id addr v prior
    · subst e
      cases step with
      | write checked =>
        refine ⟨checked, ?_⟩
        by_cases more : Event.write id addr v prior ∈ es
        · rw [(ih rest more).2]
          funext a; by_cases eq : a = addr <;> simp [update, eq]
        · exact (ReplayFrame.unwritten tail (fun x hx =>
            (rest x hx).resolve_right (fun eq => more (eq ▸ hx)))).1
    · have same : mid id = m id := by
        have keep := (only _ List.mem_cons_self).resolve_right hit
        cases step with
        | read => rfl
        | write =>
          simp only [ReplayFrame.Keeps] at keep
          funext a; simp [update, Ne.symm keep]
      obtain ⟨check, out⟩ := ih rest ((List.mem_cons.mp member).resolve_left (Ne.symm hit))
      constructor
      · cases prior <;> simp_all only [priorMatches]
      · rw [out]; funext a; simp [update, same]

def writePort (cs : List Nat) (v g : Nat) (prior : Option Nat) : PortSpec :=
  ⟨cs, v, .write prior, .when g⟩

def matchesWrite (cs : List Nat) (v g : Nat) (prior : Option Nat) (p : PortSpec) : Bool :=
  match p.portKind, p.activation with
  | .write old, .when c => old == prior && c == g && p.addressColumns == cs && p.valueColumn == v
  | _, _ => false

private theorem portEq {cs v g prior p} (h : matchesWrite cs v g prior p = true) :
    p = writePort cs v g prior := by
  obtain ⟨a, b, kind, act⟩ := p
  cases kind <;> cases act <;> simp [matchesWrite] at h
  obtain ⟨⟨⟨rfl, rfl⟩, rfl⟩, rfl⟩ := h
  rfl

def hasWrite (id : Nat) (cs : List Nat) (v g : Nat) (prior : Option Nat) :=
  circuit.catalog.any fun m => m.memoryId == id && m.ports.any (matchesWrite cs v g prior)

/-- Every write to this memory must match the designated port. The port may be inactive. -/
theorem onlyWrite {w : circuit.Assignment} {id cs v g prior}
    (off : List Nat) (inactive : ∀ c ∈ off, circuit.memoryWitness w c = 0)
    (sole : ∀ mem ∈ circuit.catalog, mem.memoryId = id → ∀ p ∈ mem.ports,
      ReplayFrame.quiet off p = true ∨ matchesWrite cs v g prior p = true) :
    ∀ e ∈ circuit.events w, ReplayFrame.Keeps id e ∨
      e = .write id (cs.map (word w)) (word w v) (prior.map (word w)) := by
  intro e he
  obtain ⟨mem, hm, he⟩ := List.mem_flatMap.mp he
  obtain ⟨p, hp, he⟩ := List.mem_flatMap.mp he
  by_cases act : active (circuit.memoryWitness w) p.activation
  · cases hk : p.portKind with
    | read => simp [portEvent, act, hk] at he; subst e; left; trivial
    | write old =>
      simp [portEvent, act, hk] at he
      subst e
      by_cases same : mem.memoryId = id
      · rcases sole mem hm same p hp with quiet | shape
        · cases ha : p.activation with
          | always | «unless» => simp [ReplayFrame.quiet, hk, ha] at quiet
          | when c =>
            have hc : c ∈ off := by simpa [ReplayFrame.quiet, hk, ha] using quiet
            simp [active, ha, inactive c hc] at act
        · rw [portEq shape] at hk ⊢; right; rw [same]; cases hk; rfl
      · exact Or.inl same
  · simp [portEvent, act] at he

/-- A read away from the only write address sees the incoming memory, in either port order. -/
theorem readOther {id addr v prior m es f a x} (replay : Replay m es f)
    (only : ∀ e ∈ es, ReplayFrame.Keeps id e ∨ e = .write id addr v prior)
    (different : a ≠ addr) (read : Event.read id a x ∈ es) : m id a = some x := by
  induction replay with
  | nil => cases read
  | @cons m mid f e es step tail ih =>
    rcases List.mem_cons.mp read with eq | mem
    · subst e; cases step; assumption
    have same : mid id a = m id a := by
      have h := only e List.mem_cons_self
      cases step with
      | read => rfl
      | write =>
        rcases h with keep | eq
        · simp only [ReplayFrame.Keeps] at keep
          simp [update, Ne.symm keep]
        · cases eq; simp [update, different]
    rw [← same]
    exact ih (fun e he => only e (List.mem_cons_of_mem _ he)) mem

theorem checkedWrite {w m f id cs v g prior} (replay : Replay m (circuit.events w) f)
    (off : List Nat) (inactive : ∀ c ∈ off, circuit.memoryWitness w c = 0)
    (sole : ∀ mem ∈ circuit.catalog, mem.memoryId = id → ∀ p ∈ mem.ports,
      ReplayFrame.quiet off p = true ∨ matchesWrite cs v g prior p = true)
    (has : hasWrite id cs v g prior = true)
    (on : gate w g) :
    priorMatches m id (cs.map (word w)) (prior.map (word w)) ∧
    f id = update m id (cs.map (word w)) (word w v) id := by
  have activeGate : circuit.memoryWitness w g = 1 := on
  apply replayWrite replay
  · exact onlyWrite off inactive sole
  · simp only [hasWrite, List.any_eq_true, Bool.and_eq_true, beq_iff_eq] at has
    obtain ⟨mem, hm, same, p, hp, shape⟩ := has
    rw [portEq shape] at hp
    refine List.mem_flatMap.mpr ⟨mem, hm, List.mem_flatMap.mpr ⟨_, hp, ?_⟩⟩
    simp only [writePort, portEvent, active, activeGate, beq_self_eq_true, ite_true, same]
    exact List.mem_cons_self

/-- An active sole writer stores its value at its address and leaves every other cell. -/
theorem written {w m f id cs v g} (replay : Replay m (circuit.events w) f)
    (sole : ∀ mem ∈ circuit.catalog, mem.memoryId = id → ∀ p ∈ mem.ports,
      ReplayFrame.quiet [] p = true ∨ matchesWrite cs v g none p = true)
    (has : hasWrite id cs v g none = true)
    (on : gate w g) (a : Address) :
    f id a = if a = cs.map (word w) then some (word w v) else m id a := by
  rw [(checkedWrite replay [] (by simp) sole has on).2]
  simp [update]

end EffectPorts
