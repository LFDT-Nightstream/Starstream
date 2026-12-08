import EffectPorts
import EffectOperands

open StarstreamCircuit CircuitRow NightstreamFPrime.Application NightstreamFPrime.Spec
open NightstreamFPrime.Layout.R1CS NightstreamFPrime.Spec.Nebula.MemoryTrace
open ExecutionRows RangeRows

namespace EffectDictionary

set_option maxRecDepth 8192
set_option maxHeartbeats 1000000

def slot (w : circuit.Assignment) := word w (column "COL_METHOD_INDEX")
def lookup := column "COL_METHOD_LOOKUP"
private def address (i : Nat) := column "COL_METHOD_TABLE_ADDR" i
private def value (i : Nat) := column "COL_METHOD_HASH_VALUE" i

/-- A decoded dictionary entry. An injective dictionary excludes aliases for
the same effect, as required by Rust's method-table validation. -/
structure Dictionary (name : Int → String) (m : MemoryState) : Prop where
  unique : Function.Injective name
  decodes : ∀ (key : Int) (limbs : Nat → Nat),
    (∀ i : Fin 8, m 16 [8*key+i] = some (limbs i : Int)) → name key = EffectOperands.identity limbs

private theorem noWrites (w : circuit.Assignment) : ∀ e ∈ circuit.events w, ReplayFrame.Keeps 16 e :=
  ReplayFrame.rowKeeps 16 w [] (by simp) (by decide)

theorem keep {m f w name} (replay : Replay m (circuit.events w) f) (d : Dictionary name m) :
    Dictionary name f :=
  ⟨d.unique, by rw [(ReplayFrame.unwritten replay (noWrites w)).1]; exact d.decodes⟩

theorem nameOfRow {m f w name} (replay : Replay m (circuit.events w) f) (d : Dictionary name m)
    (satisfied : circuit.Sat w) (on : circuit.env w lookup = 1) : name (slot w) = EffectOperands.effect w := by
  apply d.decodes _ (fun i => (circuit.env w (value i)).val)
  intro i
  let row (j : Fin 8) : Row := ⟨varLC lookup, lc [(column "COL_METHOD_INDEX",8),(one, Fin.ofNat fieldModulus j.val)], varLC (address j)⟩
  have mem : ∀ j : Fin 8, row j ∈ rows1.map TaggedRow.row ∨ row j ∈ rows2.map TaggedRow.row := by decide
  have eqn : (row i).Holds (circuit.env w) := satisfied.2 _ (by
    rcases mem i with h | h
    · exact fromChunk _ rfl 1 rfl h
    · exact fromChunk _ rfl 2 rfl h)
  have hone : circuit.env w one = 1 := satisfied.1
  simp [row, Row.Holds, varLC, lc, LinearCombination.eval, on, hone] at eqn
  have addr : word w (address i) = 8*slot w + i := by
    unfold slot word
    rw [← eqn]
    have hi := i.isLt
    have bound : (circuit.env w (column "COL_METHOD_INDEX")).val < 2^29 := SignerAddress.index_bound w satisfied
    simp only [Fin.val_add, Fin.val_mul]
    change (((8 * _ % fieldModulus + i.val % fieldModulus) % fieldModulus : Nat) : Int) = _
    unfold fieldModulus
    omega
  have gate : EffectPorts.gate w lookup := congrArg (fun x : F => (x.val : Int)) on
  have port : ∀ j : Fin 8, EffectPorts.hasRead 16 [address j] (value j) lookup = true := by decide
  have read := (ReplayFrame.unwritten replay (noWrites w)).2 _ _ (EffectPorts.readEvent (port i) gate)
  change m 16 [word w (address i)] = _ at read
  rwa [addr] at read

end EffectDictionary
