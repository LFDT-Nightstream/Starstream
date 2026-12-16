import TraceRefinement.Statement

open Veil StarstreamCircuit lean_bridge
open ProtogaLattice.Protocols.Memory.MemoryTrace (MemoryState Replay)
open CircuitRow (word)
open SignerROM (assertSignedBySelector requestedSigner)
open SignerBridge (Preloaded signerMember)
open PGLApplication (F)
open PopEffectHandlerFrame (popEffectHandlerFrameSelector effectDepthBefore effectDepthAfter)

namespace TraceRefinement.Proof

set_option maxRecDepth 8192

def RowAvailable (events : EventSet) (w : circuit.Assignment) : Prop :=
  ∀ op : ExecutionRows.Opcode, circuit.env w op.selector = 1 → rowEvent w op ∈ events

theorem traceEvents_available {rows w} (hw : w ∈ rows) : RowAvailable (traceEvents rows) w := by
  intro op active
  apply (Quint.Set.mem_ofList _ _).2
  exact List.mem_flatMap.mpr ⟨w, hw, List.mem_map.mpr ⟨op, List.mem_filter.mpr
    ⟨by cases op <;> decide, by simp [active]⟩, rfl⟩⟩

theorem matchingStepOfBranch {events w s t branch} (op : ExecutionRows.Opcode)
    (active : circuit.env w op.selector = 1) (observed : rowEvent w op = t.last_event)
    (step : BridgeStep events s branch t) : MatchingStep events w s t :=
  ⟨⟨op, active, observed⟩, rfl, branch, step⟩

def rowRegisters (w : circuit.Assignment) (side : String) : Registers :=
  let readAt (name : String) (i : Nat) := word w (CircuitRow.column (name ++ side) i)
  let read (name : String) := readAt name 0
  ⟨read "COL_TX_PHASE", read "COL_CURR", read "COL_CURR_PHASE", read "COL_CALL_SP",
   read "COL_EFFECT_HEAD", read "COL_EFFECT_DEPTH", read "COL_EFFECT_ARENA_LEN",
   read "COL_METHOD_DICTIONARY_LEN", (List.range 4).map (readAt "COL_PENDING_VALUE"),
   (List.range 8).map (readAt "COL_PENDING_METHOD"), read "COL_NEXT_UTXO_ID", read "COL_INSTANCE_DEPTH", read "COL_NEXT_TOKEN_ID"⟩

theorem registersIn (w : circuit.Assignment) :
    registers (circuit.stateIn w) = rowRegisters w "_BEFORE" := rfl

theorem registersOut (w : circuit.Assignment) :
    registers (circuit.stateOut w) = rowRegisters w "_AFTER" := rfl

end TraceRefinement.Proof
