import TraceRefinement.Spec.Steps
import TraceRefinement.Circuit.OutputRows
import TraceRefinement.Statement
import TraceRefinement.Circuit.FrameMemory

open StarstreamCircuit Starstream
open ProtogaLattice.Protocols.Memory.MemoryTrace (MemoryState Replay)
open CircuitRow (word)
open SignerROM (assertSignedBySelector requestedSigner)
open SignerBridge (Preloaded signerMember)
open PGLApplication (F)
open PopEffectHandlerFrame (popEffectHandlerFrameSelector effectDepthBefore effectDepthAfter)

namespace TraceRefinement.Proof

set_option maxRecDepth 8192

/-- Opcode proofs establish execution. The trace induction adds guest ownership
once both represented boundaries are available. -/
def ExecutesRow (w : circuit.Assignment) (s t : SpecState) : Prop :=
  ∃ e, MatchesEvent w e ∧ Starstream.step s e = some t

theorem executesRow {w s t event} (op : ExecutionRows.Opcode)
    (active : circuit.env w op.selector = 1) (observed : rowEvent w op = event)
    (step : Starstream.step s event = some t) : ExecutesRow w s t :=
  ⟨event, ⟨op, active, observed⟩, step⟩

def rowRegisters (w : circuit.Assignment) (side : String) : Registers :=
  Registers.readFrom fun name i => word w (CircuitRow.column (name ++ side) i)

theorem registersIn (w : circuit.Assignment) :
    registers (circuit.stateIn w) = rowRegisters w "_BEFORE" := rfl

theorem registersOut (w : circuit.Assignment) :
    registers (circuit.stateOut w) = rowRegisters w "_AFTER" := rfl

/-- For steps that preserve the four Lean scan fields definitionally,
only the corresponding circuit equalities need a proof. -/
theorem outputStable {op w} {s : SpecState} (other : ¬OutputRows.outputOpcode op)
    (sel : ExecutionRows.Selected op w) (satisfied : circuit.Sat w)
    (scan : OutputScan (registers (circuit.stateIn w)) s) :
    OutputScan (rowRegisters w "_AFTER") s := by
  obtain ⟨cursor, remaining, ordinal, coord⟩ := scan
  obtain ⟨first, second, third⟩ := OutputRows.stable
    (fun h => other (h.imp_left Or.inl)) sel satisfied
  have fourth := OutputRows.coordStable (fun h => other (.inl (.inr (.inl h)))) sel satisfied
  exact ⟨first.trans cursor, second.trans remaining, third.trans ordinal, fourth.trans coord⟩

theorem lastInputRunning {r : Registers} {s : SpecState} (run : r.txPhase = txPhaseCode .Running) :
    r.txPhase = txPhaseCode .Loading → r.lastInputHasAbi = if lastInputHasAbi s then 1 else 0 :=
  fun loading => absurd (run.symm.trans loading) (by decide)

/-- Decode either side of the call handoff with the same operand functions. -/
theorem pendingArguments {w} (side : String)
    (same : ∀ i : Fin 4, word w (CircuitRow.column ("COL_PENDING_VALUE" ++ side) i) =
      word w (CircuitRow.column "COL_ARGUMENT_ROOT" i)) :
    Operands.arguments w = (rowRegisters w side).pending := by
  change _ = ((List.range 4).map fun i => word w (CircuitRow.column ("COL_PENDING_VALUE" ++ side) i))
  apply List.map_congr_left
  intro i hi
  exact (same ⟨i, List.mem_range.mp hi⟩).symm

theorem pendingIdentity {w} (side : String)
    (same : ∀ i : Fin 8, word w (CircuitRow.column ("COL_PENDING_METHOD" ++ side) i) =
      word w (CircuitRow.column "COL_METHOD_HASH_VALUE" i)) :
    Operands.eventIdentity w =
      Operands.decodeIdentity fun i => ((rowRegisters w side).pendingIdentity[i]!).toNat := by
  apply Operands.decodeIdentity_congr
  intro i
  have limb := same i
  have cell : ((List.range 8).map fun j => word w (CircuitRow.column ("COL_PENDING_METHOD" ++ side) j))[i.val]! =
      word w (CircuitRow.column ("COL_PENDING_METHOD" ++ side) i) := by fin_cases i <;> rfl
  change _ = (((List.range 8).map fun j => word w (CircuitRow.column ("COL_PENDING_METHOD" ++ side) j))[i.val]!).toNat
  rw [cell, limb]
  rfl

/-- Constructor calls, method calls and attachments require a running coordinator in a script or handler body. -/
theorem scriptCallGuard {op w m s} (which : ExecutionRows.scriptCall op)
    (sel : ExecutionRows.Selected op w) (satisfied : circuit.Sat w)
    (rep : Represents (registers (circuit.stateIn w)) m s) :
    s.tx_phase = .Running ∧ is_coord s.curr = true ∧
    Allowed s .NewUtxo ∧ Allowed s .CallMethod ∧ Allowed s .CallCoordinator := by
  have tx := rep.txPhase
  have stack := rep.stack
  have phase := rep.currPhase
  have curr := rep.curr
  rw [registersIn] at tx stack phase curr
  have exec : op.isExecution = true := by cases op <;> first | rfl | exact absurd which (by decide)
  have running := ExecutionRows.rowRunning sel satisfied exec
  have txPhase : s.tx_phase = .Running := by
    have eq := running.1.symm.trans tx
    revert eq
    cases s.tx_phase <;> decide
  have nonempty : 0 < Slots.length s.call_stack := stack ▸ ExecutionRows.rowStackPositive sel satisfied exec
  obtain ⟨phaseIn, _⟩ := ExecutionRows.scriptCallPhase which sel satisfied
  have live : s.curr_cid_phase = .Executing ∨ s.curr_cid_phase = .EffectHandlerExecuting := by
    change word w (CircuitRow.column "COL_CURR_PHASE_BEFORE") = _ at phase
    change word w (CircuitRow.column "COL_CURR_PHASE_BEFORE") = 0 ∨ word w (CircuitRow.column "COL_CURR_PHASE_BEFORE") = 4 at phaseIn
    simp only [phase] at phaseIn
    revert phaseIn
    cases s.curr_cid_phase <;> decide
  change word w (CircuitRow.column "COL_CURR_BEFORE") = _ at curr
  obtain ⟨index, code⟩ := ExecutionRows.scriptCaller which sel satisfied
  have isCoord : s.curr = .Coord index := by
    apply coroutineCode_injective
    rw [← curr, code]
    change 4 * index = 4 * index + 0
    omega
  have turn := runningOfCode curr (ExecutionRows.rowCoroutinePositive sel satisfied exec)
  refine ⟨txPhase, by rw [isCoord]; rfl, ?_⟩
  rcases live with h | h <;> simp_all [Allowed, guest_allowed, is_token, Slots.length, List.length_pos_iff]

/-- Entry, coordinator calls, method calls and attachments save the caller in a plain program frame. -/
theorem programFrames {op : ExecutionRows.Opcode} {w m f s} (which : op = .attach ∨ op = .callMethod ∨ op = .callCoordinator ∨ op = .beginExecution)
    (sel : ExecutionRows.Selected op w) (satisfied : circuit.Sat w)
    (replay : Replay m (circuit.events w) f)
    (rep : Represents (registers (circuit.stateIn w)) m s) (args : List Int) (identity : Option EventIdentity) :
    CallFrames f (s.call_stack ++ [{
      kind := .ProgramCall, caller := s.curr,
      expected_arguments := args, expected_result := UNIT_VALUE,
      expected_identity := identity, saved_phase := s.curr_cid_phase,
      saved_effect_head := s.effect_head, saved_effect_depth := s.effect_local_depth }]) := by
  have pushing : op.pushes = true := by rcases which with rfl | rfl | rfl | rfl <;> rfl
  have stack := rep.stack
  rw [registersIn] at stack
  have saves := ExecutionRows.pushSaves pushing sel satisfied
  have address : word w FrameMemory.frame = (s.call_stack.length : Int) :=
    (ExecutionRows.writeFrameAddress pushing sel satisfied).trans stack
  have writes := FrameMemory.pushWrites pushing sel satisfied replay
  rw [address] at writes
  obtain ⟨plain, flag⟩ := ExecutionRows.programFrame which sel satisfied
  have effectCell : word w FrameMemory.isEffect = 0 := congrArg (fun x : F => (x.val : Int)) plain
  have ctorCell : word w FrameMemory.constructor = 0 := congrArg (fun x : F => (x.val : Int)) flag
  exact rep.frames.push _ writes ⟨rep.curr,
    ⟨fun on => (by rw [effectCell] at on; cases on), fun kind => (by cases kind)⟩,
    ⟨fun on => (by rw [ctorCell] at on; cases on), fun kind => (by cases kind)⟩,
    saves.1.trans rep.currPhase, saves.2.1.trans rep.head, saves.2.2.trans rep.depth⟩

/-- The entry script and an imported script receive the same program frame. -/
theorem pendingCoordinator {op w} (which : op = .callCoordinator ∨ op = .beginExecution)
    (sel : ExecutionRows.Selected op w) (satisfied : circuit.Sat w) (s t : SpecState)
    (stack : t.call_stack = (enter_fresh_coordinator s
      (Operands.eventIdentity w) (Operands.arguments w)).call_stack) :
    PendingCall (rowRegisters w "_AFTER") t := by
  let script := Operands.eventIdentity w
  let arguments := Operands.arguments w
  have top : Slots.last (enter_fresh_coordinator s script arguments).call_stack = {
      kind := .ProgramCall, caller := s.curr, expected_arguments := arguments,
      expected_result := UNIT_VALUE, expected_identity := some script,
      saved_phase := s.curr_cid_phase, saved_effect_head := s.effect_head,
      saved_effect_depth := s.effect_local_depth } := by
    simp [enter_fresh_coordinator, push_instance, frame_for, Slots.last, Slots.nth, Slots.length, List.getD_eq_getElem?_getD,
      show ¬(s.call_stack.length : Int) < 0 by omega]
  unfold PendingCall
  rw [stack, top]
  obtain ⟨args, identity⟩ := ExecutionRows.callHandoff (by rcases which with rfl | rfl <;> decide) sel satisfied
  exact ⟨pendingArguments "_AFTER" args, congrArg some (pendingIdentity "_AFTER" identity)⟩

end TraceRefinement.Proof
