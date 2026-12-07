import StarstreamCircuit.Encoding
import Quint
import SignerBridge
import BoundaryReplay

quint_module "signer.json" (main := signer_probe) (declared := false)
end signer_probe

open StarstreamCircuit signer_probe
open NightstreamFPrime.Spec.Nebula.MemoryTrace (MemoryState Replay)
open CircuitRow (word)
open SignerROM (assertSignedBySelector requestedSigner)
open SignerBridge (Preloaded signerMember)
open NightstreamFPrime.Spec (F)
open PopEffectHandlerFrame (popEffectHandlerFrameSelector effectDepthBefore effectDepthAfter)

namespace TraceRefinement

abbrev SpecState := State FieldAbstractType
abbrev Allowed (th : Theory) (s : SpecState) (op : Opcode) :=
  action_allowed (χ := FieldAbstractType) op th s = true

/-- A signer step records the requested signer ID while preserving the Starstream state. -/
private theorem assertSignedByStep {w : circuit.Assignment}
    (th : Theory) (s : SpecState) (allowed : Allowed th s .AssertSignedBy)
    (hk : requestedSigner w ∈ s.state.tx_signers) :
    relationalTransitionSystem.tr th s .assert_signed_by { s with last_event := .AssertSignedByEvent (requestedSigner w) } := by
  simp only [relationalTransitionSystem, Next, NextAct, assert_signed_by.ext.derived_eq,
    assert_signed_by.ext.tr]
  exact ⟨requestedSigner w, hk, allowed, hk, rfl⟩

def afterPop (w : circuit.Assignment) (s : SpecState) (head : Int) : SpecState :=
  { last_event := .PopEffectHandlerFrameEvent, state := { s.state with
      effect_head := (Quint.List.nth s.state.effect_arena head).parent
      effect_local_depth := word w effectDepthAfter } }

/-- Match the exported depth update to the state-changing Quint action. -/
private theorem popEffectHandlerFrameStep (w : circuit.Assignment) (satisfied : circuit.Sat w)
    (selected : circuit.env w popEffectHandlerFrameSelector = 1) (th : Theory) (s : SpecState)
    (allowed : Allowed th s .PopEffectHandlerFrame) (head : Int)
    (present : s.state.effect_head = some head) (positive : 0 < s.state.effect_local_depth)
    (depth : s.state.effect_local_depth = word w effectDepthBefore) :
    relationalTransitionSystem.tr th s .pop_effect_handler_frame_1 (afterPop w s head) := by
  have decrement := PopEffectHandlerFrame.depthDecrement w satisfied selected (depth ▸ positive)
  simp only [relationalTransitionSystem, Next, NextAct, pop_effect_handler_frame_1.ext.derived_eq,
    pop_effect_handler_frame_1.ext.tr]
  refine ⟨allowed, positive, ?_, ?_⟩
  all_goals
    dsimp +instances only [FieldRepresentation.get, FieldRepresentation.setSingle, getFrom,
      setIn, id, CanonicalField.set, IteratedArrow.curry, IteratedArrow.uncurry,
      FieldUpdatePat.match, IteratedProd.patCmp, Option.elim, ↓reduceIte]
    rw [present]
  unfold afterPop
  rw [decrement, ← depth]
  simp only [eq_self, ite_true]

/-- Consecutive rows share their intermediate abstract state. -/
inductive Steps (step : circuit.Assignment → SpecState → SpecState → Prop) :
    SpecState → List circuit.Assignment → SpecState → Prop
  | nil (s) : Steps step s [] s
  | cons {s t u w ws} : step w s t → Steps step t ws u → Steps step s (w :: ws) u

def MatchesEvent (w : circuit.Assignment) : signer_probe.Event → Label → Prop
  | .AssertSignedByEvent k, .assert_signed_by => circuit.env w assertSignedBySelector = 1 ∧ k = requestedSigner w
  | .PopEffectHandlerFrameEvent, .pop_effect_handler_frame_1 => circuit.env w popEffectHandlerFrameSelector = 1
  | _, _ => False

/-- The carried registers used by these two actions. The same layout applies at
both boundaries. Look up each position by its before-column in the export. -/
structure Registers where
  txPhase : Int
  curr : Int
  currPhase : Int
  stackLength : Int
  head : Int
  depth : Int

def registers (carried : List F) : Registers :=
  let columns := (circuit.continuity.flatMap (·.links)).map Prod.snd
  let read (name : String) : Int := (carried[columns.idxOf (CircuitRow.column name)]!).val
  ⟨read "COL_TX_PHASE_BEFORE", read "COL_CURR_BEFORE", read "COL_CURR_PHASE_BEFORE",
   read "COL_CALL_SP_BEFORE", read "COL_EFFECT_HEAD_BEFORE", read "COL_EFFECT_DEPTH_BEFORE"⟩

private def rowRegisters (w : circuit.Assignment) (side : String) : Registers :=
  let read (name : String) := word w (CircuitRow.column (name ++ side))
  ⟨read "COL_TX_PHASE", read "COL_CURR", read "COL_CURR_PHASE", read "COL_CALL_SP",
   read "COL_EFFECT_HEAD", read "COL_EFFECT_DEPTH"⟩

private theorem registersIn (w : circuit.Assignment) :
    registers (circuit.stateIn w) = rowRegisters w "_BEFORE" := rfl

private theorem registersOut (w : circuit.Assignment) :
    registers (circuit.stateOut w) = rowRegisters w "_AFTER" := rfl

def txPhaseCode : TxPhase → Int
  | .Loading => Encoding.TxPhase.Loading
  | .Running => Encoding.TxPhase.Running
  | .Finished => Encoding.TxPhase.Finished

def phaseCode : CurrPhase → Int
  | .Executing => Encoding.CurrPhase.Executing
  | .ConstructorExecuting => Encoding.CurrPhase.ConstructorExecuting
  | .Registering => Encoding.CurrPhase.Registering
  | .EffectHandlerExecuting => Encoding.CurrPhase.EffectHandlerExecuting
  | .CtorEnterPending => Encoding.CurrPhase.CtorEnterPending
  | .CallEnterPending => Encoding.CurrPhase.CallEnterPending
  | .CallResultPending => Encoding.CurrPhase.CallResultPending
  | .NewResourceHandlePending => Encoding.CurrPhase.NewResourceHandlePending
  | .EffectHandlerPending => Encoding.CurrPhase.EffectHandlerPending
  | .EffectResumePending => Encoding.CurrPhase.EffectResumePending

def coroutineCode : CoroutineId → Int
  | .Coord i => Encoding.packCoroutine i Encoding.CoroutineKind.Coord
  | .Utxo i => Encoding.packCoroutine i Encoding.CoroutineKind.Utxo
  | .Token i => Encoding.packCoroutine i Encoding.CoroutineKind.Token

def headCode : Option Int → Int
  | none => 0
  | some i => i+1

/-- Relates a circuit boundary to a Quint state for the signer/pop refinement. -/
structure Represents (carried : List F) (memory : MemoryState) (s : SpecState) : Prop where
  size : carried.length = (circuit.continuity.flatMap (·.links)).length
  txPhase : (registers carried).txPhase = txPhaseCode s.state.tx_phase
  curr : (registers carried).curr = coroutineCode s.state.curr
  currPhase : (registers carried).currPhase = phaseCode s.state.curr_cid_phase
  stack : (registers carried).stackLength = Quint.List.length s.state.call_stack
  head : (registers carried).head = headCode s.state.effect_head
  depth : (registers carried).depth = s.state.effect_local_depth
  nullHead : memory BoundaryReplay.effectScopeParentId [0] = none
  parents : ∀ i v, memory BoundaryReplay.effectScopeParentId [i+1] = some v → 0 ≤ i ∧ i < Quint.List.length s.state.effect_arena ∧
    v = headCode (Quint.List.nth s.state.effect_arena i).parent
  tokenDepth : ∀ i, s.state.curr = .Token i → s.state.effect_local_depth = 0

private def quintOpcode : ExecutionRows.Opcode → Opcode
  | .assertSignedBy => .AssertSignedBy
  | .popEffectHandlerFrame => .PopEffectHandlerFrame

private theorem guardOfBoundary {w op m s} (th : Theory) (sel : ExecutionRows.Selected op w)
    (satisfied : circuit.Sat w) (rep : Represents (circuit.stateIn w) m s) :
    Allowed th s (quintOpcode op) := by
  have tx := rep.txPhase
  have stack := rep.stack
  have phase := rep.currPhase
  rw [registersIn] at tx stack phase
  have running : s.state.tx_phase = .Running := by
    have eq := (ExecutionRows.running sel satisfied).1.symm.trans tx
    revert eq
    cases s.state.tx_phase <;> decide
  have nonempty : 0 < Quint.List.length s.state.call_stack := by
    have := ExecutionRows.stackPositive sel satisfied
    change word w (CircuitRow.column "COL_CALL_SP_BEFORE") = _ at stack
    omega
  have live : s.state.curr_cid_phase = .Executing ∨ s.state.curr_cid_phase = .ConstructorExecuting ∨
      s.state.curr_cid_phase = .Registering ∨ s.state.curr_cid_phase = .EffectHandlerExecuting := by
    have bound := ExecutionRows.guestPhase sel satisfied
    change word w (CircuitRow.column "COL_CURR_PHASE_BEFORE") = _ at phase
    rw [phase] at bound
    revert bound
    cases s.state.curr_cid_phase <;> decide
  have classes : op = .popEffectHandlerFrame → ∀ i, s.state.curr ≠ .Token i := by
    rintro rfl i hc
    have depth := rep.depth
    rw [registersIn] at depth
    change word w effectDepthBefore = _ at depth
    have positive : 0 < s.state.effect_local_depth := depth ▸ ExecutionRows.popDepthPositive sel satisfied
    exact (ne_of_gt positive) (rep.tokenDepth _ hc)
  clear tx stack phase rep sel satisfied
  cases th
  rcases live with h | h | h | h <;> cases hc : s.state.curr <;> cases op <;>
    simp_all [Allowed, quintOpcode, action_allowed, guest_executing, FieldRepresentation.get, getFrom]

/-- One accepted row constructs its abstract successor from its input boundary. -/
private theorem advance {w op m f s} (th : Theory) (sel : ExecutionRows.Selected op w)
    (satisfied : circuit.Sat w) (replay : Replay m (circuit.events w) f)
    (rep : Represents (circuit.stateIn w) m s)
    (membership : op = .assertSignedBy → requestedSigner w ∈ s.state.tx_signers) :
    ∃ t : SpecState, (∃ label, MatchesEvent w t.last_event label ∧ relationalTransitionSystem.tr th s label t) ∧
      Represents (circuit.stateOut w) f t ∧ t.state.tx_signers = s.state.tx_signers := by
  have allowed := guardOfBoundary th sel satisfied rep
  have parents := BoundaryReplay.parentPreserved sel replay
  obtain ⟨_, tx, curr, phase, stack, head, depth, nullHead, parentMap, tokenDepth⟩ := rep
  rw [registersIn] at tx curr phase stack head depth
  have running := ExecutionRows.running sel satisfied
  have ht := running.2.trans (running.1.symm.trans tx)
  have hc := (ExecutionRows.currPreserved sel satisfied).trans curr
  have hp := (ExecutionRows.phasePreserved sel satisfied).trans phase
  have hs := (ExecutionRows.stackPreserved sel satisfied).trans stack
  cases op with
  | assertSignedBy =>
    refine ⟨{ s with last_event := .AssertSignedByEvent (requestedSigner w) },
      ⟨.assert_signed_by, ⟨sel.active, rfl⟩, assertSignedByStep th s allowed (membership rfl)⟩, ?_, rfl⟩
    constructor <;> try first | rw [registersOut] | rw [parents]
    exacts [rfl, ht, hc, hp, hs, (ExecutionRows.signerHead sel satisfied).trans head,
      (ExecutionRows.signerDepth sel satisfied).trans depth, nullHead, parentMap, tokenDepth]
  | popEffectHandlerFrame =>
    have read := BoundaryReplay.popReadsParent sel satisfied replay
    change word w (CircuitRow.column "COL_EFFECT_HEAD_BEFORE") = _ at head
    rw [head] at read
    cases he : s.state.effect_head with
    | none => rw [he] at read; simp [headCode, nullHead] at read
    | some i =>
      rw [he] at read
      have parent := (parentMap _ _ read).2.2
      have positive := ExecutionRows.popDepthPositive sel satisfied
      change word w effectDepthBefore = _ at depth
      have pos : 0 < s.state.effect_local_depth := depth ▸ positive
      refine ⟨afterPop w s i, ⟨.pop_effect_handler_frame_1, sel.active,
        popEffectHandlerFrameStep w satisfied sel.active th s allowed i he pos depth.symm⟩, ?_, rfl⟩
      constructor <;> try first | rw [registersOut] | rw [parents]
      exacts [rfl, ht, hc, hp, hs, parent, rfl, nullHead, parentMap, fun j hj => False.elim
        ((ne_of_gt pos) (tokenDepth j hj))]

def Supported (w : circuit.Assignment) : Prop :=
  ∃ op : ExecutionRows.Opcode, circuit.env w op.selector = 1

def MatchingStep (th : Theory) (w : circuit.Assignment) (s t : SpecState) : Prop :=
  ∃ label, MatchesEvent w t.last_event label ∧ relationalTransitionSystem.tr th s label t

private theorem walk (th : Theory) (rows : List circuit.Assignment)
    {input output : List F} {m final : MemoryState} {s : SpecState}
    (firstRow : rows.head?.map circuit.stateIn = some input)
    (lastRow : rows.getLast?.map circuit.stateOut = some output)
    (chain : rows.IsChain (fun a b => circuit.stateOut a = circuit.stateIn b))
    (replay : Replay m (rows.flatMap circuit.events) final)
    (satisfied : ∀ w ∈ rows, circuit.Sat w)
    (supported : ∀ w ∈ rows, Supported w)
    (members : ∀ w ∈ rows, circuit.env w assertSignedBySelector = 1 → requestedSigner w ∈ s.state.tx_signers)
    (rep : Represents input m s) :
    ∃ t, Steps (MatchingStep th) s rows t ∧ Represents output final t ∧ t.state.tx_signers = s.state.tx_signers := by
  induction rows generalizing input m s with
  | nil => simp at firstRow
  | cons w ws ih =>
    simp only [List.head?_cons, Option.map_some, Option.some.injEq] at firstRow
    subst input
    obtain ⟨op, active⟩ := supported w List.mem_cons_self
    have satRow := satisfied w List.mem_cons_self
    have sel := ExecutionRows.selectedOfActive satRow active
    obtain ⟨mid, replayRow, replayTail⟩ := BoundaryReplay.split (xs := circuit.events w) replay
    obtain ⟨t, step, repOut, signers⟩ := advance th sel satRow replayRow rep (by
      rintro rfl
      exact members w List.mem_cons_self active)
    cases ws with
    | nil =>
      simp at lastRow
      subst output
      cases replayTail
      exact ⟨t, .cons step (.nil t), repOut, signers⟩
    | cons next tail =>
      have link : circuit.stateOut w = circuit.stateIn next := (List.isChain_cons_cons.mp chain).1
      obtain ⟨u, steps, finalRep, finalSigners⟩ := ih (input := circuit.stateIn next) rfl
        (by simpa using lastRow) (List.isChain_cons_cons.mp chain).2 replayTail
        (fun z hz => satisfied z (List.mem_cons_of_mem _ hz))
        (fun z hz => supported z (List.mem_cons_of_mem _ hz))
        (fun z hz active => signers ▸ members z (List.mem_cons_of_mem _ hz) active) (link ▸ repOut)
      exact ⟨u, .cons step steps, finalRep, finalSigners.trans signers⟩

/-- Forward simulation for any accepted signer/pop execution, from a represented
input and transaction signer preload to a represented output. The caller supplies
neither abstract intermediate states nor per-row semantic guards. -/
theorem traceRefinement {input output initial final rows} (th : Theory) (s : SpecState)
    (run : circuit.ValidRun input output initial final rows)
    (preload : Preloaded initial s.state.tx_signers)
    (rep : Represents input initial s)
    (supported : ∀ w ∈ rows, Supported w) :
    ∃ t, Steps (MatchingStep th) s rows t ∧ Represents output final t ∧ Preloaded final t.state.tx_signers := by
  obtain ⟨t, steps, boundary, sameSigners⟩ := walk th rows run.1 run.2.1 run.2.2.2.1 (BoundaryReplay.replayRows.mpr run.2.2.2.2)
    (fun w hw => (run.2.2.1 w hw).1) supported
    (fun _ hw active => signerMember run hw active preload) rep
  exact ⟨t, steps, boundary, sameSigners ▸ SignerBridge.preloadPreserved (BoundaryReplay.replayRows.mpr run.2.2.2.2) preload⟩

/-- A supported segment may be surrounded by arbitrary opcodes. Its memory
boundaries are obtained from replay of the full run. -/
theorem segmentRefinement {input output initial final} (th : Theory) (prior : List circuit.Assignment)
    (w : circuit.Assignment) (tail later : List circuit.Assignment)
    (run : circuit.ValidRun input output initial final (prior ++ (w :: tail) ++ later))
    (supported : ∀ row ∈ w :: tail, Supported row) :
    ∃ m f, Replay initial (prior.flatMap circuit.events) m ∧ Replay f (later.flatMap circuit.events) final ∧
      ∀ (s : SpecState), Preloaded initial s.state.tx_signers → Represents (circuit.stateIn w) m s →
        ∃ t, Steps (MatchingStep th) s (w :: tail) t ∧
          Represents (circuit.stateOut ((w :: tail).getLast (by simp))) f t ∧ Preloaded f t.state.tx_signers := by
  obtain ⟨m, f, before, segment, after⟩ := BoundaryReplay.slice prior w tail later run
  exact ⟨m, f, before, after, fun s preload rep =>
    traceRefinement th s segment (SignerBridge.preloadPreserved before preload) rep supported⟩

/-- info: 'TraceRefinement.segmentRefinement' depends on axioms: [propext, Classical.choice, Quot.sound] -/
#guard_msgs in
#print axioms segmentRefinement

end TraceRefinement
