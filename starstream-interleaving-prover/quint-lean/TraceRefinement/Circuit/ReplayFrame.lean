import StarstreamCircuit

open StarstreamCircuit PGLApplication
open ProtogaLattice.Protocols.Memory.MemoryTrace

namespace ReplayFrame

/-- An event that leaves memory `id` unwritten. -/
def Keeps (id : Nat) : Event → Prop
  | .read .. => True
  | .write m .. => m ≠ id

/-- A port that cannot write while the gates in `off` are zero. -/
def quiet (off : List Nat) (p : PortSpec) : Bool :=
  match p.portKind, p.activation with
  | .read, _ => true
  | .write _, .when c => off.contains c
  | .write _, _ => false

/-- A row writes memory `id` only through ports gated by a column outside `off`. -/
theorem rowKeeps (id : Nat) (w : circuit.Assignment) (off : List Nat)
    (zero : ∀ c ∈ off, circuit.memoryWitness w c = 0)
    (ports : ∀ m ∈ circuit.catalog, m.memoryId = id → ∀ p ∈ m.ports, quiet off p = true) :
    ∀ e ∈ circuit.events w, Keeps id e := by
  intro e he
  obtain ⟨m, hm, he⟩ := List.mem_flatMap.mp he
  obtain ⟨p, hp, he⟩ := List.mem_flatMap.mp he
  by_cases act : active (circuit.memoryWitness w) p.activation
  · cases hk : p.portKind with
    | read => simp [portEvent, act, hk] at he; subst e; trivial
    | write prior =>
      simp [portEvent, act, hk] at he
      subst e
      intro same
      have gate := ports m hm same p hp
      cases ha : p.activation with
      | always => simp [quiet, hk, ha] at gate
      | «unless» c => simp [quiet, hk, ha] at gate
      | when c =>
        have hc : c ∈ off := by simpa [quiet, hk, ha] using gate
        simp [ha, active, zero c hc] at act
  · simp [portEvent, act] at he

/-- Replay leaves an unwritten memory unchanged, so each of its reads returns
the initial contents. -/
theorem unwritten {id : Nat} {m f : MemoryState} {es : List Event} (replay : Replay m es f)
    (safe : ∀ e ∈ es, Keeps id e) :
    f id = m id ∧ ∀ a v, .read id a v ∈ es → m id a = some v := by
  induction replay with
  | nil => simp
  | @cons m mid f e es step tail ih =>
    obtain ⟨frame, reads⟩ := ih (fun x hx => safe x (List.mem_cons_of_mem _ hx))
    have one : mid id = m id := by
      cases step with
      | read => rfl
      | write =>
        have ne := safe _ List.mem_cons_self
        simp only [Keeps] at ne
        funext addr
        simp [update, Ne.symm ne]
    refine ⟨frame.trans one, ?_⟩
    intro a v he
    rcases List.mem_cons.mp he with eq | mem
    · subst e; cases step; assumption
    · rw [← one]; exact reads _ _ mem

/-- Project replay to a single cell. Scanning writes from left to right also
handles several writes to the same cell in a single row. -/
def cellAfter (id : Nat) (address : Address) (v : Option Int) (e : Event) : Option Int :=
  match e with
  | .read .. => v
  | .write m a x _ => if id = m ∧ address = a then some x else v

theorem replayCell {m f es} (replay : Replay m es f) (id : Nat) (a : Address) :
    f id a = es.foldl (cellAfter id a) (m id a) := by
  induction replay with
  | nil => rfl
  | @cons m mid f e es step tail ih =>
    rw [List.foldl_cons, ih]
    congr 1
    cases step with
    | read => rfl
    | write =>
      simp only [update, cellAfter]
      split <;> split <;> simp_all

/-- The list of writes to one cell can be computed from that memory's own
ports. This eliminates unrelated memories before unfolding the circuit. -/
theorem foldCatalog (cat : List MemorySpec) (w : Witness ProtogaLattice.Params.v1Modulus) (id : Nat) (a : Address) (v : Option Int) :
    (eventsForRow cat w).foldl (cellAfter id a) v =
    (eventsForRow (cat.filter (fun m => m.memoryId == id)) w).foldl (cellAfter id a) v := by
  induction cat generalizing v with
  | nil => rfl
  | cons m ms ih =>
    by_cases same : m.memoryId = id
    · simp [eventsForRow, same, List.foldl_append] at ih ⊢
      apply ih
    · have quiet (ports : List PortSpec) (v : Option Int) :
          ((ports.flatMap fun p => match portEvent m.memoryId w p with | some e => [e] | none => []).foldl (cellAfter id a) v) = v := by
        induction ports generalizing v with
        | nil => rfl
        | cons p ps tail =>
          simp only [List.flatMap_cons, List.foldl_append, tail]
          cases hk : p.portKind <;> by_cases act : active w p.activation <;>
            simp [portEvent, hk, act, cellAfter, Ne.symm same]
      simp only [List.filter_cons, beq_iff_eq, same, ↓reduceIte]
      change ((_ ++ eventsForRow ms w).foldl _ v) = _
      rw [List.foldl_append]
      change (eventsForRow ms w).foldl _ ((m.ports.flatMap fun p => match portEvent m.memoryId w p with | some e => [e] | none => []).foldl _ v) = _
      rw [quiet, ih]

end ReplayFrame
