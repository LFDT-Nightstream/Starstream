import TraceRefinement.Circuit.EffectPorts
import TraceRefinement.Bridge.Operands

open StarstreamCircuit CircuitRow PGLApplication PGLApplication ProtogaLattice
open PGLApplication ProtogaLattice ProtogaLattice.Exec.Circuit ProtogaLattice.Protocols.Memory.MemoryTrace
open ExecutionRows RangeRows

namespace EffectDictionary

set_option maxRecDepth 8192
set_option maxHeartbeats 1000000

def slot (w : circuit.Assignment) := word w (column "COL_METHOD_INDEX")
def lookup := column "COL_METHOD_LOOKUP"
private def address (i : Nat) := column "COL_METHOD_TABLE_ADDR" i
private def value (i : Nat) := column "COL_METHOD_HASH_VALUE" i

/-- The verifier-supplied dictionary length carried by every row. -/
def length (w : circuit.Assignment) := word w (column "COL_METHOD_DICTIONARY_LEN_BEFORE")
private def after := column "COL_METHODS_AFTER_INDEX"

/-- Eight 32-bit limbs of a method or effect identity in the verifier's method dictionary. -/
abbrev MethodHash := Fin 8 → UInt32

def decodeMethod (m : MethodHash) : Starstream.EventIdentity :=
  Operands.decodeIdentity fun i => if h : i < 8 then (m ⟨i, h⟩).toNat else 0

/-- The method dictionary ROM with eight 32-bit limbs per entry, zero-padded
outside the populated entries to match Nebula's ROM image.
All other memories come from the transaction's remaining preload. -/
def withMethodROM (rest : MemoryState) (methods : List MethodHash) : MemoryState :=
  fun m a =>
    if m = MethodMemory.table then
      match a with
      | [addr] =>
        if 0 ≤ addr then
          match methods[(addr / 8).toNat]? with
          | some hash => some ((hash ⟨(addr % 8).toNat, by omega⟩).toNat : Int)
          | none => some 0
        else some 0
      | _ => some 0
    else rest m a

/-- The decoded entries below the dictionary length. Distinct slots name distinct
effects, as required by Rust's method-table validation. Slots at or beyond the
length are unconstrained: the ROM image pads them and no lookup reaches them. -/
structure Dictionary (name : Int → Starstream.EventIdentity) (m : MemoryState) (len : Int) : Prop where
  unique : ∀ a b : Int, 0 ≤ a → a < len → 0 ≤ b → b < len → name a = name b → a = b
  decodes : ∀ (key : Int) (limbs : Nat → Nat), 0 ≤ key → key < len →
    (∀ i : Fin 8, m MethodMemory.table [8*key+i] = some (limbs i : Int)) → name key = Operands.decodeIdentity limbs

theorem lengthPreserved {w} (satisfied : circuit.Sat w) :
    word w (column "COL_METHOD_DICTIONARY_LEN_AFTER") = length w := by
  let row : Row Params.v1Modulus := ⟨lc [(column "COL_METHOD_DICTIONARY_LEN_BEFORE",1),(column "COL_METHOD_DICTIONARY_LEN_AFTER",-1)],
    varLC one, lc [], 0⟩
  have mem : row ∈ rows1.map TaggedRow.row := by decide
  have h := satisfied.2 _ (fromChunk _ rfl 1 rfl mem)
  have oneEq : circuit.env w one = 1 := satisfied.1
  simp [row, Row.holds_bilinear, lc, varLC, Lin.eval, oneEq] at h
  have eq : circuit.env w (column "COL_METHOD_DICTIONARY_LEN_AFTER") =
      circuit.env w (column "COL_METHOD_DICTIONARY_LEN_BEFORE") :=
    (sub_eq_zero.mp (by simpa [sub_eq_add_neg] using h)).symm
  exact congrArg (fun x : F => (x.val : Int)) eq

/-- An active lookup selects a slot below the dictionary length. -/
theorem slotBound {w} (satisfied : circuit.Sat w) (on : circuit.env w lookup = 1) :
    0 ≤ slot w ∧ slot w < length w := by
  let row : Row Params.v1Modulus := ⟨varLC lookup, lc [(column "COL_METHOD_DICTIONARY_LEN_BEFORE",1),(column "COL_METHOD_INDEX",-1),
    (one,-1),(after,-1)], lc [], 0⟩
  have mem : row ∈ rows1.map TaggedRow.row := by decide
  have h := satisfied.2 _ (fromChunk _ rfl 1 rfl mem)
  have oneEq : circuit.env w one = 1 := satisfied.1
  simp [row, Row.holds_bilinear, lc, varLC, Lin.eval, oneEq, on] at h
  have eq : circuit.env w (column "COL_METHOD_DICTIONARY_LEN_BEFORE") =
      circuit.env w after + 1 + circuit.env w (column "COL_METHOD_INDEX") := by
    simpa [neg_add] using eq_neg_of_add_eq_zero_left h
  have index : (circuit.env w (column "COL_METHOD_INDEX")).val < 2^29 := SignerAddress.index_bound w satisfied
  have rest : (circuit.env w after).val < 2^29 := by
    let ts := termsFor rows68 "COL_METHODS_AFTER_INDEX" after
    apply bounded w satisfied after 29 ts (fromChunk _ rfl 68 (chunk := rows68) rfl (by decide))
    · have bits : ∀ t ∈ ts, bitRow t.1 ∈ rows68.map TaggedRow.row := by decide
      exact fun t ht => fromChunk _ rfl 68 rfl (bits t ht)
    · decide
  have vals := congrArg Fin.val eq
  simp only [Fin.val_add, show (1 : F).val = 1 by rfl] at vals
  unfold slot length word
  unfold Params.v1Modulus at vals
  omega

private theorem noWrites (w : circuit.Assignment) : ∀ e ∈ circuit.events w, ReplayFrame.Keeps MethodMemory.table e :=
  ReplayFrame.rowKeeps MethodMemory.table w [] (by simp) (by decide)

theorem keep {m f w name len} (replay : Replay m (circuit.events w) f) (d : Dictionary name m len) :
    Dictionary name f len :=
  ⟨d.unique, by rw [(ReplayFrame.unwritten replay (noWrites w)).1]; exact d.decodes⟩

theorem nameOfRow {m f w name} (replay : Replay m (circuit.events w) f) (d : Dictionary name m (length w))
    (satisfied : circuit.Sat w) (on : circuit.env w lookup = 1) : name (slot w) = Operands.eventIdentity w := by
  apply d.decodes _ (fun i => (circuit.env w (value i)).val) (slotBound satisfied on).1 (slotBound satisfied on).2
  intro i
  let row (j : Fin 8) : Row Params.v1Modulus := ⟨varLC lookup, lc [(column "COL_METHOD_INDEX",8),(one, Fin.ofNat Params.v1Modulus j.val)], varLC (address j), 0⟩
  have mem : ∀ j : Fin 8, row j ∈ rows1.map TaggedRow.row ∨ row j ∈ rows2.map TaggedRow.row := by decide
  have eqn : (row i).Holds (circuit.env w) := satisfied.2 _ (by
    rcases mem i with h | h
    · exact fromChunk _ rfl 1 rfl h
    · exact fromChunk _ rfl 2 rfl h)
  have hone : circuit.env w one = 1 := satisfied.1
  simp [row, Row.holds_bilinear, varLC, lc, Lin.eval, on, hone] at eqn
  have addr : word w (address i) = 8*slot w + i := by
    unfold slot word
    rw [← eqn]
    have hi := i.isLt
    have bound : (circuit.env w (column "COL_METHOD_INDEX")).val < 2^29 := SignerAddress.index_bound w satisfied
    simp only [Fin.val_add, Fin.val_mul]
    change (((8 * _ % Params.v1Modulus + i.val % Params.v1Modulus) % Params.v1Modulus : Nat) : Int) = _
    unfold Params.v1Modulus
    omega
  have gate : EffectPorts.gate w lookup := congrArg (fun x : F => (x.val : Int)) on
  have port : ∀ j : Fin 8, EffectPorts.hasRead MethodMemory.table [address j] (value j) lookup = true := by decide
  have read := (ReplayFrame.unwritten replay (noWrites w)).2 _ _ (EffectPorts.readEvent (port i) gate)
  change m MethodMemory.table [word w (address i)] = _ at read
  rwa [addr] at read

end EffectDictionary
