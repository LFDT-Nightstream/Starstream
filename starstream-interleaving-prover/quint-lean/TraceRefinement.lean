import Quint
import SignerBridge
import PopEffectHandlerFrame

quint_module "signer.json" (main := signer_probe) (declared := false)
end signer_probe

open StarstreamCircuit signer_probe
open NightstreamFPrime.Spec.Nebula.MemoryTrace (MemoryState)
open CircuitRow (word)
open SignerROM (assertSignedBySelector requestedSigner)
open SignerBridge (withSignerROM signerSet requestedSigner_mem)
open PopEffectHandlerFrame (popEffectHandlerFrameSelector effectDepthBefore effectDepthAfter)

namespace TraceRefinement

abbrev SpecState := State FieldAbstractType
abbrev Allowed (th : Theory) (s : SpecState) (op : Opcode) :=
  action_allowed (χ := FieldAbstractType) op th s = true

/-- A signer step records the requested signer ID while preserving the Starstream state. -/
theorem transactionSignerStep {input output final ws w} (rest : MemoryState) (keys : List UInt64)
    (run : circuit.ValidRun input output (withSignerROM rest keys) final ws) (member : w ∈ ws)
    (selected : circuit.env w assertSignedBySelector = 1)
    (th : Theory) (s : SpecState) (allowed : Allowed th s .AssertSignedBy)
    (signers : s.state.tx_signers = signerSet keys) :
    relationalTransitionSystem.tr th s .assert_signed_by { s with last_event := .AssertSignedByEvent (requestedSigner w) } := by
  have hk : requestedSigner w ∈ s.state.tx_signers := signers ▸ requestedSigner_mem rest keys run member selected
  simp only [relationalTransitionSystem, Next, NextAct, assert_signed_by.ext.derived_eq,
    assert_signed_by.ext.tr]
  exact ⟨requestedSigner w, hk, allowed, hk, rfl⟩

def afterPop (w : circuit.Assignment) (s : SpecState) (head : Int) : SpecState :=
  { last_event := .PopEffectHandlerFrameEvent, state := { s.state with
      effect_head := (Quint.List.nth s.state.effect_arena head).parent
      effect_local_depth := word w effectDepthAfter } }

/-- Match the exported depth update to the state-changing Quint action. -/
theorem popStep (w : circuit.Assignment) (satisfied : circuit.Sat w)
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

/-- Assumed correspondence between one concrete transition row and its two abstract
boundaries. Each constructor prescribes the successor from the supplied pre-state. -/
inductive RowView (th : Theory) : circuit.Assignment → SpecState → SpecState → Prop
  | assert_signed_by {w s} (selected : circuit.env w assertSignedBySelector = 1) (allowed : Allowed th s .AssertSignedBy)
      : RowView th w s { s with last_event := .AssertSignedByEvent (requestedSigner w) }
  | pop_effect_handler_frame {w s} (selected : circuit.env w popEffectHandlerFrameSelector = 1) (allowed : Allowed th s .PopEffectHandlerFrame)
      (head : Int) (present : s.state.effect_head = some head) (positive : 0 < s.state.effect_local_depth)
      (depth : s.state.effect_local_depth = word w effectDepthBefore) : RowView th w s (afterPop w s head)

/-- Consecutive rows share their intermediate abstract state. -/
inductive Steps (step : circuit.Assignment → SpecState → SpecState → Prop) :
    SpecState → List circuit.Assignment → SpecState → Prop
  | nil (s) : Steps step s [] s
  | cons {s t u w ws} : step w s t → Steps step t ws u → Steps step s (w :: ws) u

def MatchesEvent (w : circuit.Assignment) : signer_probe.Event → Label → Prop
  | .AssertSignedByEvent k, .assert_signed_by => circuit.env w assertSignedBySelector = 1 ∧ k = requestedSigner w
  | .PopEffectHandlerFrameEvent, .pop_effect_handler_frame_1 => circuit.env w popEffectHandlerFrameSelector = 1
  | _, _ => False

/-- Every decoded row in the segment takes its corresponding Veil transition,
in order, with the same endpoints and the operand observed in the post-state. -/
theorem traceRefinement {input output final} (rest : MemoryState) (keys : List UInt64)
    (th : Theory) (priorRows rows suffix : List circuit.Assignment) {s t : SpecState}
    (run : circuit.ValidRun input output (withSignerROM rest keys) final (priorRows ++ rows ++ suffix))
    (signers : s.state.tx_signers = signerSet keys)
    (views : Steps (RowView th) s rows t) :
    Steps (fun w a b => ∃ label, MatchesEvent w b.last_event label ∧
      relationalTransitionSystem.tr th a label b) s rows t := by
  generalize traceEq : priorRows ++ rows ++ suffix = fullRun at run
  have inside : ∀ w ∈ rows, w ∈ fullRun := by intro w hw; simp [← traceEq, hw]
  clear traceEq
  induction views with
  | nil => exact .nil _
  | @cons a b c w ws view _ ih =>
    have member := inside w List.mem_cons_self
    have tailRows := fun z hz => inside z (List.mem_cons_of_mem _ hz)
    cases view with
    | assert_signed_by active allowed =>
      exact Steps.cons (t := { a with last_event := .AssertSignedByEvent (requestedSigner w) }) ⟨.assert_signed_by, ⟨active, rfl⟩,
        transactionSignerStep rest keys run member active th a allowed signers⟩ (ih signers tailRows)
    | pop_effect_handler_frame active allowed head present positive depth =>
      exact Steps.cons (t := afterPop w a head) ⟨.pop_effect_handler_frame_1, active,
        popStep w (run.2.2.1 w member).1 active th a allowed head present positive depth⟩ (ih signers tailRows)

/-- info: 'TraceRefinement.traceRefinement' depends on axioms: [propext, Classical.choice, Quot.sound] -/
#guard_msgs in
#print axioms traceRefinement

end TraceRefinement
