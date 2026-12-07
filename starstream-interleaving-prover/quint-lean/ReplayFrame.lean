import StarstreamCircuit

open StarstreamCircuit NightstreamFPrime.Application
open NightstreamFPrime.Spec.Nebula.MemoryTrace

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

end ReplayFrame
