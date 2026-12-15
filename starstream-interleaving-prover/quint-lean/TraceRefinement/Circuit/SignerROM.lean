import TraceRefinement.Circuit.CircuitRow
import TraceRefinement.Circuit.ReplayFrame
import SignerAddress

open PGLApplication ProtogaLattice ProtogaLattice.Protocols.Memory.MemoryTrace
open PGLApplication ProtogaLattice ProtogaLattice.Exec.Circuit
open StarstreamCircuit RangeRows CircuitRow

namespace SignerROM

set_option maxRecDepth 4096

def assertSignedBySelector := column "COL_SEL_ASSERT_SIGNED_BY"
def signerSlot := column "COL_METHOD_INDEX"
def signerKeyAddress (i : Nat) := column "COL_SIGNER_KEY_ADDR" i
def signerKeyLimb (i : Nat) := column "COL_METHOD_HASH_VALUE" i
/-- The signer ID supplied as the argument to AssertSignedBy on this row. -/
def requestedSigner (w : circuit.Assignment) := word w (signerKeyLimb 0) + 2^32 * word w (signerKeyLimb 1)

-- A field equation over the active address bus also holds over the integers,
-- since the index decomposition leaves headroom for 2 * index + 1.
theorem address (w : circuit.Assignment) (sat : circuit.Sat w)
    (active : circuit.env w assertSignedBySelector = 1) (i : Fin 2) :
    word w (signerKeyAddress i) = 2 * word w signerSlot + i.val := by
  have bound : (circuit.env w signerSlot).val < 2^29 := SignerAddress.index_bound w sat
  let row (j : Fin 2) : Row Params.v1Modulus :=
    ⟨varLC assertSignedBySelector, lc [(signerSlot, 2), (one, Fin.ofNat Params.v1Modulus j.val)], varLC (signerKeyAddress j), 0⟩
  have eq : (row i).Holds (circuit.env w) := SignerAddress.addressRows w sat i
  have hone : circuit.env w one = 1 := sat.1
  simp [row, Row.holds_bilinear, lc, varLC, Lin.eval, active, hone] at eq
  unfold word
  rw [← eq]
  have hi := i.isLt
  simp only [Fin.val_add, Fin.val_mul]
  change (((2 * _ % Params.v1Modulus + i.val % Params.v1Modulus) % Params.v1Modulus : Nat) : Int) = _
  unfold Params.v1Modulus
  omega

private def readPort (a v : Nat) : PortSpec := ⟨[a], v, .read, .when assertSignedBySelector⟩
def keyROM : MemorySpec := ⟨18, .rom, [readPort (signerKeyAddress 0) (signerKeyLimb 0), readPort (signerKeyAddress 1) (signerKeyLimb 1)]⟩
def presentROM : MemorySpec := ⟨19, .rom, [readPort signerSlot circuit.oneColumn]⟩

private theorem hasRead (w : circuit.Assignment) (active : circuit.env w assertSignedBySelector = 1)
    (m : MemorySpec) (hm : m ∈ circuit.catalog) (a v : Nat) (hp : readPort a v ∈ m.ports) :
    Event.read m.memoryId [word w a] (word w v) ∈ circuit.events w := by
  apply List.mem_flatMap.mpr
  refine ⟨m, hm, List.mem_flatMap.mpr ⟨_, hp, ?_⟩⟩
  have h : circuit.memoryWitness w assertSignedBySelector = 1 := by
    change ((circuit.env w assertSignedBySelector).val : Int) = 1
    rw [active]
    rfl
  have he : portEvent m.memoryId (circuit.memoryWitness w) (readPort a v) =
      some (.read m.memoryId [word w a] (word w v)) := by
    simp only [portEvent, readPort, ProtogaLattice.Protocols.Memory.MemoryTrace.active, h,
      beq_self_eq_true, ite_true, List.map_cons, List.map_nil]
    rfl
  rw [he]
  exact List.mem_cons_self

-- All catalog entries with these IDs have read ports only.
private theorem readsOnly (id : Nat) (hid : id = 18 ∨ id = 19) (w : circuit.Assignment) :
    ∀ e ∈ circuit.events w, ReplayFrame.Keeps id e :=
  ReplayFrame.rowKeeps id w [] (by simp) (by rcases hid with rfl | rfl <;> decide)

private theorem traceReadsOnly (id : Nat) (hid : id = 18 ∨ id = 19) (trace : List circuit.Assignment) :
    ∀ e ∈ trace.flatMap circuit.events, ReplayFrame.Keeps id e := by
  intro e he
  obtain ⟨w, _, he⟩ := List.mem_flatMap.mp he
  exact readsOnly id hid w e he

/-- Both signer memories retain their transaction preload through a valid run. -/
theorem preserved {initial final : MemoryState} {trace : List circuit.Assignment}
    (replay : Replay initial (trace.flatMap circuit.events) final)
    (id : Nat) (isSigner : id = 18 ∨ id = 19) : final id = initial id :=
  (ReplayFrame.unwritten replay (traceReadsOnly id isSigner trace)).1

/-- Concrete facts about the initial signer ROMs for an arbitrary active row
anywhere in an accepted trace. -/
theorem initialReads {input output initial final trace w}
    (run : circuit.ValidRun input output initial final trace) (hw : w ∈ trace)
    (active : circuit.env w assertSignedBySelector = 1) :
    initial 19 [word w signerSlot] = some 1 ∧
    initial 18 [2 * word w signerSlot] = some (word w (signerKeyLimb 0)) ∧
    initial 18 [2 * word w signerSlot + 1] = some (word w (signerKeyLimb 1)) := by
  obtain ⟨_, _, rowsSat, _, replay⟩ := run
  have sat := (rowsSat w hw).1
  have fromRow (id : Nat) (hi : id = 18 ∨ id = 19) (a : Address) (v : Int)
      (h : .read id a v ∈ circuit.events w) : initial id a = some v := by
    have replay' : Replay initial (trace.flatMap circuit.events) final := by
      rw [eventsForTrace, List.flatMap_map] at replay
      exact replay
    exact (ReplayFrame.unwritten replay' (traceReadsOnly id hi trace)).2 a v
      (List.mem_flatMap.mpr ⟨w, hw, h⟩)
  have keyMem : ("signer_key", keyROM) ∈ circuit.memories := by
    apply List.mem_of_getElem? (i := 18); rfl
  have presMem : ("signer_present", presentROM) ∈ circuit.memories := by
    apply List.mem_of_getElem? (i := 19); rfl
  have hp := hasRead w active presentROM (List.mem_map_of_mem presMem) _ _ List.mem_cons_self
  have oneVal : word w circuit.oneColumn = 1 := by unfold word; rw [sat.1]; rfl
  rw [oneVal] at hp
  refine ⟨fromRow 19 (Or.inr rfl) _ _ hp, ?_, ?_⟩
  · have h := hasRead w active keyROM (List.mem_map_of_mem keyMem) _ _ List.mem_cons_self
    have read := fromRow 18 (Or.inl rfl) _ _ h
    rw [show word w (signerKeyAddress 0) = 2 * word w signerSlot by simpa using address w sat active 0] at read
    exact read
  · have h := hasRead w active keyROM (List.mem_map_of_mem keyMem) _ _
                (List.mem_cons_of_mem _ List.mem_cons_self)
    have read := fromRow 18 (Or.inl rfl) _ _ h
    rw [show word w (signerKeyAddress 1) = 2 * word w signerSlot + 1 by exact address w sat active 1] at read
    exact read

end SignerROM
