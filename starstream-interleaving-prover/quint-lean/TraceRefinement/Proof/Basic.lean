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
  Registers.readFrom fun name i => word w (CircuitRow.column (name ++ side) i)

theorem registersIn (w : circuit.Assignment) :
    registers (circuit.stateIn w) = rowRegisters w "_BEFORE" := rfl

theorem registersOut (w : circuit.Assignment) :
    registers (circuit.stateOut w) = rowRegisters w "_AFTER" := rfl

/-- Both constructor calls and attachments require a running coordinator in a script or handler body. -/
theorem scriptCallGuard {op w m s} (which : ExecutionRows.scriptCall op)
    (sel : ExecutionRows.Selected op w) (satisfied : circuit.Sat w)
    (rep : Represents (registers (circuit.stateIn w)) m s) :
    s.state.tx_phase = .Running ∧ «starstream::is_coord» s.state.curr = true ∧
    Allowed s .NewUtxo ∧ Allowed s .CallMethod := by
  have tx := rep.txPhase
  have stack := rep.stack
  have phase := rep.currPhase
  have curr := rep.curr
  rw [registersIn] at tx stack phase curr
  have running := ExecutionRows.rowRunning sel satisfied
  have txPhase : s.state.tx_phase = .Running := by
    have eq := running.1.symm.trans tx
    revert eq
    cases s.state.tx_phase <;> decide
  have nonempty : 0 < Quint.List.length s.state.call_stack := stack ▸ ExecutionRows.rowStackPositive sel satisfied
  obtain ⟨phaseIn, _⟩ := ExecutionRows.scriptCallPhase which sel satisfied
  have live : s.state.curr_cid_phase = .Executing ∨ s.state.curr_cid_phase = .EffectHandlerExecuting := by
    change word w (CircuitRow.column "COL_CURR_PHASE_BEFORE") = _ at phase
    change word w (CircuitRow.column "COL_CURR_PHASE_BEFORE") = 0 ∨ word w (CircuitRow.column "COL_CURR_PHASE_BEFORE") = 4 at phaseIn
    simp only [phase] at phaseIn
    revert phaseIn
    cases s.state.curr_cid_phase <;> decide
  change word w (CircuitRow.column "COL_CURR_BEFORE") = _ at curr
  obtain ⟨index, code⟩ := ExecutionRows.scriptCaller which sel satisfied
  have isCoord : s.state.curr = .Coord index := by
    apply coroutineCode_injective
    rw [← curr, code]
    change 4 * index = 4 * index + 0
    omega
  have turn := runningOfCode curr (ExecutionRows.rowCoroutinePositive sel satisfied)
  refine ⟨txPhase, by rw [isCoord]; rfl, ?_⟩
  rcases live with h | h <;> simp_all [Allowed, action_allowed, FieldRepresentation.get, getFrom]

end TraceRefinement.Proof
