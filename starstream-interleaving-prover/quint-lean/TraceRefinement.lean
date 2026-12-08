import StarstreamCircuit.Encoding
import EffectActions
import SignerBridge
import EffectMemory
import EffectPath
import DispatchContext

open Veil StarstreamCircuit signer_probe
open NightstreamFPrime.Spec.Nebula.MemoryTrace (MemoryState Replay)
open CircuitRow (word)
open SignerROM (assertSignedBySelector requestedSigner)
open SignerBridge (Preloaded signerMember)
open NightstreamFPrime.Spec (F)
open PopEffectHandlerFrame (popEffectHandlerFrameSelector effectDepthBefore effectDepthAfter)

namespace TraceRefinement

set_option maxRecDepth 8192

/-- A signer step records the requested signer ID while preserving the Starstream state. -/
private theorem assertSignedByStep {w : circuit.Assignment}
    (th : BaseTheory) (s : SpecState) (allowed : Allowed th s .AssertSignedBy)
    (hk : requestedSigner w ∈ s.state.tx_signers) :
    (relationalTransitionSystem (EffectOperands.frameId w) (EffectOperands.effect w) (EffectOperands.arguments w)).tr ⟨⟩ s .assert_signed_by { s with last_event := .AssertSignedByEvent (requestedSigner w) } := by
  simp only [relationalTransitionSystem, Next, NextAct, assert_signed_by.ext.derived_eq,
    assert_signed_by.ext.tr]
  exact ⟨requestedSigner w, hk, allowed, hk, rfl⟩

def afterPop (w : circuit.Assignment) (s : SpecState) (head : Int) : SpecState :=
  { last_event := .PopEffectHandlerFrameEvent, state := { s.state with
      effect_head := (Quint.List.nth s.state.effect_arena head).parent
      effect_local_depth := word w effectDepthAfter } }

/-- Match the exported depth update to the state-changing Quint action. -/
private theorem popEffectHandlerFrameStep (w : circuit.Assignment) (satisfied : circuit.Sat w)
    (selected : circuit.env w popEffectHandlerFrameSelector = 1) (th : BaseTheory) (s : SpecState)
    (allowed : Allowed th s .PopEffectHandlerFrame) (head : Int)
    (present : s.state.effect_head = some head) (positive : 0 < s.state.effect_local_depth)
    (depth : s.state.effect_local_depth = word w effectDepthBefore) :
    (relationalTransitionSystem (EffectOperands.frameId w) (EffectOperands.effect w) (EffectOperands.arguments w)).tr ⟨⟩ s .pop_effect_handler_frame_1 (afterPop w s head) := by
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

abbrev frameOperand := EffectOperands.frameId

def MatchesEvent (w : circuit.Assignment) : signer_probe.Event → Label (frameOperand w) (EffectOperands.effect w) (EffectOperands.arguments w) → Prop
  | .AssertSignedByEvent k, .assert_signed_by => circuit.env w assertSignedBySelector = 1 ∧ k = requestedSigner w
  | .PopEffectHandlerFrameEvent, .pop_effect_handler_frame_1 => circuit.env w popEffectHandlerFrameSelector = 1
  | .PushEffectHandlerFrameEvent id, .push_effect_handler_frame =>
    circuit.env w ExecutionRows.Opcode.pushEffectHandlerFrame.selector = 1 ∧ id = frameOperand w
  | .AddEffectHandlerEvent effect, .add_effect_handler_4 =>
    circuit.env w ExecutionRows.Opcode.addEffectHandler.selector = 1 ∧ effect = EffectOperands.effect w
  | .RaiseEffectEvent e, .raise_effect => circuit.env w ExecutionRows.Opcode.raiseEffect.selector = 1 ∧
    e.effect = EffectOperands.effect w ∧ e.arguments = EffectOperands.arguments w
  | .SkipEffectHandlerEvent, .skip_effect_handler_7 => circuit.env w ExecutionRows.Opcode.skipEffectHandler.selector = 1
  | .EnterEffectHandlerEvent e, .enter_effect_handler_10 =>
    circuit.env w ExecutionRows.Opcode.enterEffectHandler.selector = 1 ∧
    e.frame_id = frameOperand w ∧ e.effect = EffectOperands.effect w ∧ e.arguments = EffectOperands.arguments w
  | _, _ => False

/-- The carried control registers shared by the supported actions. The same layout applies at
both boundaries. Look up each position by its before-column in the export. -/
structure Registers where
  txPhase : Int
  curr : Int
  currPhase : Int
  stackLength : Int
  head : Int
  depth : Int
  arenaLength : Int

def registers (carried : List F) : Registers :=
  let columns := (circuit.continuity.flatMap (·.links)).map Prod.snd
  let read (name : String) : Int := (carried[columns.idxOf (CircuitRow.column name)]!).val
  ⟨read "COL_TX_PHASE_BEFORE", read "COL_CURR_BEFORE", read "COL_CURR_PHASE_BEFORE",
   read "COL_CALL_SP_BEFORE", read "COL_EFFECT_HEAD_BEFORE", read "COL_EFFECT_DEPTH_BEFORE", read "COL_EFFECT_ARENA_LEN_BEFORE"⟩

private def rowRegisters (w : circuit.Assignment) (side : String) : Registers :=
  let read (name : String) := word w (CircuitRow.column (name ++ side))
  ⟨read "COL_TX_PHASE", read "COL_CURR", read "COL_CURR_PHASE", read "COL_CALL_SP",
   read "COL_EFFECT_HEAD", read "COL_EFFECT_DEPTH", read "COL_EFFECT_ARENA_LEN"⟩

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

/-- Relates a circuit boundary to a Quint state for signer checks, scope mutations and effect dispatch. -/
structure Represents (carried : List F) (memory : MemoryState) (s : SpecState) : Prop where
  size : carried.length = (circuit.continuity.flatMap (·.links)).length
  txPhase : (registers carried).txPhase = txPhaseCode s.state.tx_phase
  curr : (registers carried).curr = coroutineCode s.state.curr
  currPhase : (registers carried).currPhase = phaseCode s.state.curr_cid_phase
  stack : (registers carried).stackLength = Quint.List.length s.state.call_stack
  head : (registers carried).head = headCode s.state.effect_head
  depth : (registers carried).depth = s.state.effect_local_depth
  arenaLength : (registers carried).arenaLength = Quint.List.length s.state.effect_arena
  nullHead : memory BoundaryReplay.effectScopeParentId [0] = none
  parents : ∀ i v, memory BoundaryReplay.effectScopeParentId [i+1] = some v → 0 ≤ i ∧ i < Quint.List.length s.state.effect_arena ∧
    v = headCode (Quint.List.nth s.state.effect_arena i).parent
  dispatch : DispatchContext coroutineCode memory s
  localScopes : s.state.curr_cid_phase ≠ .EffectHandlerPending → LocalScopes s.state.effect_arena s.state.effect_head s.state.effect_local_depth
  tokenDepth : ∀ i, s.state.curr = .Token i → s.state.effect_local_depth = 0

private def quintOpcode : ExecutionRows.GuestOpcode → Opcode
  | .assertSignedBy => .AssertSignedBy
  | .popEffectHandlerFrame => .PopEffectHandlerFrame
  | .pushEffectHandlerFrame => .PushEffectHandlerFrame
  | .addEffectHandler => .AddEffectHandler

private theorem guardOfBoundary {w op m s} (th : BaseTheory) (sel : ExecutionRows.GuestSelected op w)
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
  have addClass : op = .addEffectHandler → ∀ i, s.state.curr ≠ .Token i := by
    rintro rfl i hc
    have depth := rep.depth
    rw [registersIn] at depth
    have positive := (ExecutionRows.addScope sel satisfied).1
    change word w effectDepthBefore = _ at depth
    exact (ne_of_gt (depth ▸ positive : 0 < s.state.effect_local_depth)) (rep.tokenDepth _ hc)
  have pushClass : op = .pushEffectHandlerFrame → ∀ i, s.state.curr ≠ .Token i := by
    rintro rfl i hc
    have encoded := rep.curr
    rw [registersIn, hc] at encoded
    exact ExecutionRows.eventOwnerNotToken (Or.inl rfl) sel satisfied i encoded
  clear tx stack phase rep sel satisfied
  cases th
  rcases live with h | h | h | h <;> cases hc : s.state.curr <;> cases op <;>
    simp_all [Allowed, quintOpcode, action_allowed, guest_executing, FieldRepresentation.get, getFrom]

/-- One accepted row constructs its abstract successor from its input boundary. -/
private theorem advance {w op m f s} (th : BaseTheory) (sel : ExecutionRows.GuestSelected op w)
    (satisfied : circuit.Sat w) (replay : Replay m (circuit.events w) f)
    (rep : Represents (circuit.stateIn w) m s)
    (membership : op = .assertSignedBy → requestedSigner w ∈ s.state.tx_signers) :
    ∃ t : SpecState, (∃ label, MatchesEvent w t.last_event label ∧ (relationalTransitionSystem (frameOperand w) (EffectOperands.effect w) (EffectOperands.arguments w)).tr ⟨⟩ s label t) ∧
      Represents (circuit.stateOut w) f t ∧ t.state.tx_signers = s.state.tx_signers := by
  have allowed := guardOfBoundary th sel satisfied rep
  obtain ⟨_, tx, curr, phase, stack, head, depth, arenaLength, nullHead, parentMap, ctx, localScopes, tokenDepth⟩ := rep
  rw [registersIn] at tx curr phase stack head depth arenaLength
  have running := ExecutionRows.running sel satisfied
  have ht := running.2.trans (running.1.symm.trans tx)
  have hc := (ExecutionRows.currPreserved sel satisfied).trans curr
  have hp := (ExecutionRows.phasePreserved sel satisfied).trans phase
  have hs := (ExecutionRows.stackPreserved sel satisfied).trans stack
  have guest : s.state.curr_cid_phase ≠ .EffectHandlerPending := by
    intro pending
    have bound := ExecutionRows.guestPhase sel satisfied
    change word w (CircuitRow.column "COL_CURR_PHASE_BEFORE") = _ at phase
    rw [phase, pending] at bound
    contradiction
  have path := localScopes guest
  cases op with
  | assertSignedBy =>
    have parents := BoundaryReplay.parentPreserved sel (by decide) replay
    have arena := (ExecutionRows.arenaStable (by decide) sel satisfied).trans arenaLength
    refine ⟨{ s with last_event := .AssertSignedByEvent (requestedSigner w) },
      ⟨.assert_signed_by, ⟨sel.active, rfl⟩, assertSignedByStep th s allowed (membership rfl)⟩, ?_, rfl⟩
    constructor <;> try first | rw [registersOut] | rw [parents]
    exacts [rfl, ht, hc, hp, hs, (ExecutionRows.signerHead sel satisfied).trans head,
      (ExecutionRows.signerDepth sel satisfied).trans depth, arena, nullHead, parentMap, contextKeepGuest (by decide) (by decide) sel replay ctx rfl guest, localScopes, tokenDepth]
  | popEffectHandlerFrame =>
    have parents := BoundaryReplay.parentPreserved sel (by decide) replay
    have arena := (ExecutionRows.arenaStable (by decide) sel satisfied).trans arenaLength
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
      have rest := LocalScopes.pop (he ▸ path) pos
      have stepDepth := PopEffectHandlerFrame.depthDecrement w satisfied sel.active positive
      rw [depth] at stepDepth
      constructor <;> try first | rw [registersOut] | rw [parents]
      exacts [rfl, ht, hc, hp, hs, parent, rfl, arena, nullHead, parentMap, contextKeepGuest (by decide) (by decide) sel replay ctx rfl guest, fun _ => by simpa only [afterPop, stepDepth] using rest, fun j hj => False.elim
        ((ne_of_gt pos) (tokenDepth j hj))]
  | pushEffectHandlerFrame =>
    let id := frameOperand w
    have bound := ExecutionRows.frameBound satisfied
    have range : «starstream::is_u32» id = true := by
      simp [«starstream::is_u32», Quint.Int.pow, id, EffectOperands.frameId, word]
      exact_mod_cast bound
    have written := EffectMemory.pushWrites sel replay (0 : Fin 3)
    change ∀ a, f BoundaryReplay.effectScopeParentId a =
      if a = [word w (CircuitRow.column "COL_EFFECT_ARENA_LEN_AFTER")] then
        some (word w (CircuitRow.column "COL_EFFECT_HEAD_BEFORE")) else m BoundaryReplay.effectScopeParentId a at written
    have alloc := ExecutionRows.pushArena sel satisfied
    change word w (CircuitRow.column "COL_EFFECT_ARENA_LEN_BEFORE") = _ at arenaLength
    rw [arenaLength] at alloc
    change word w (CircuitRow.column "COL_EFFECT_HEAD_BEFORE") = _ at head
    simp only [alloc, head] at written
    have len : 0 ≤ Quint.List.length s.state.effect_arena := by simp [Quint.List.length]
    have nonToken (i : Int) (isToken : s.state.curr = .Token i) : False := by
      rw [isToken] at curr
      exact ExecutionRows.eventOwnerNotToken (Or.inl rfl) sel satisfied i curr
    refine ⟨afterPush s id, ⟨.push_effect_handler_frame, ⟨sel.active, rfl⟩, pushStep s id allowed range⟩, ?_, rfl⟩
    constructor <;> try rw [registersOut]
    · rfl
    · exact ht
    · exact hc
    · exact hp
    · exact hs
    · exact (ExecutionRows.pushHead sel satisfied).trans alloc
    · exact (ExecutionRows.pushDepth sel satisfied).trans (congrArg (· + 1) depth)
    · change word w (CircuitRow.column "COL_EFFECT_ARENA_LEN_AFTER") = _
      simpa [afterPush, Quint.List.length] using alloc
    · rw [written]
      simpa [show 0 ≠ Quint.List.length s.state.effect_arena + 1 by omega] using nullHead
    · intro i v hv
      rw [written] at hv
      split at hv
      · rename_i eq
        have index : i = Quint.List.length s.state.effect_arena := by simpa using eq
        subst i
        have value := Option.some.inj hv
        simp [afterPush, Quint.List.length, Quint.List.nth, value.symm, show ¬(s.state.effect_arena.length : Int) < 0 by omega]
      · obtain ⟨lo, hi, value⟩ := parentMap _ _ hv
        have small : i.toNat < s.state.effect_arena.length := by unfold Quint.List.length at hi; omega
        refine ⟨lo, ?_, ?_⟩
        · simp [afterPush, Quint.List.length] at hi ⊢
          omega
        · simpa [afterPush, Quint.List.nth, List.getD_eq_getElem?_getD, List.getElem?_append_left small] using value
    · exact contextPush sel replay ctx guest alloc curr
    · exact fun _ => path.allocate id
    · exact fun i hi => False.elim (nonToken i hi)
  | addEffectHandler =>
    have facts := ExecutionRows.addScope sel satisfied
    have pos : 0 < s.state.effect_local_depth := depth ▸ facts.1
    obtain ⟨i, hi, valid⟩ := path.positive pos
    let effect := EffectOperands.effect w
    have parents := BoundaryReplay.parentPreserved sel (by decide) replay
    have arena := (ExecutionRows.arenaStable (by decide) sel satisfied).trans arenaLength
    refine ⟨afterAdd s i effect, ⟨.add_effect_handler_4, ⟨sel.active, rfl⟩,
      addStep s i effect allowed pos hi⟩, ?_, rfl⟩
    constructor <;> try first | rw [registersOut] | rw [parents]
    · rfl
    · exact ht
    · exact hc
    · exact hp
    · exact hs
    · exact facts.2.2.trans head
    · exact (ExecutionRows.addDepth sel satisfied).trans depth
    · change word w (CircuitRow.column "COL_EFFECT_ARENA_LEN_AFTER") = _
      simpa [afterAdd, Quint.List.replaceAt, Quint.List.length] using arena
    · exact nullHead
    · intro j v hv
      obtain ⟨lo, lt, parent⟩ := parentMap j v hv
      refine ⟨lo, by simpa [afterAdd, Quint.List.length, Quint.List.replaceAt] using lt, ?_⟩
      by_cases same : j.toNat = i
      · have sameInt : j = (i : Int) := by omega
        subst j
        simpa [afterAdd, Quint.List.nth, Quint.List.replaceAt, show ¬(i : Int) < 0 by omega,
          List.getD_eq_getElem?_getD, valid] using parent
      · simpa [afterAdd, Quint.List.nth, Quint.List.replaceAt, List.getD_eq_getElem?_getD,
          List.getElem?_set_ne (Ne.symm same)] using parent
    · change word w (CircuitRow.column "COL_EFFECT_HEAD_BEFORE") = _ at head
      exact contextAdd sel satisfied replay ctx guest i valid (by simpa only [hi, headCode] using head)
    · exact fun _ => path.register i effect
    · exact tokenDepth

def Supported (w : circuit.Assignment) : Prop :=
  ∃ op : ExecutionRows.Opcode, circuit.env w op.selector = 1

/-- The imported module has only row operands as parameters and an empty theory.
Reindex that theory at the observed operands for this transition. -/
private def rowTheory (th : BaseTheory) (w : circuit.Assignment) :
    Theory (frameOperand w) (EffectOperands.effect w) (EffectOperands.arguments w) :=
  match th with | ⟨⟩ => ⟨⟩

def MatchingStep (th : BaseTheory) (w : circuit.Assignment) (s t : SpecState) : Prop :=
  ∃ label, MatchesEvent w t.last_event label ∧
    (relationalTransitionSystem (frameOperand w) (EffectOperands.effect w) (EffectOperands.arguments w)).tr
      (rowTheory th w) s label t

private theorem advanceSearch {op w m f s} (th : BaseTheory)
    (which : op = .skipEffectHandler ∨ op = .enterEffectHandler) (sel : ExecutionRows.Selected op w)
    (satisfied : circuit.Sat w) (replay : Replay m (circuit.events w) f) (rep : Represents (circuit.stateIn w) m s) :
    ∃ t, MatchingStep th w s t ∧ Represents (circuit.stateOut w) f t ∧ t.state.tx_signers = s.state.tx_signers := by
  obtain ⟨_, tx, curr, phase, stack, head, depth, arenaLength, nullHead, parentMap, ctx, _, tokenDepth⟩ := rep
  rw [registersIn] at tx curr phase stack head depth arenaLength
  have running := ExecutionRows.rowRunning sel satisfied
  have ht := running.2.trans (running.1.symm.trans tx)
  have txPhase : s.state.tx_phase = .Running := by
    have eq := running.1.symm.trans tx
    revert eq; cases s.state.tx_phase <;> decide
  have stackPos := ExecutionRows.rowStackPositive sel satisfied
  have nonempty : 0 < Quint.List.length s.state.call_stack := stack ▸ stackPos
  have pending : s.state.curr_cid_phase = .EffectHandlerPending := by
    have fourteen : circuit.env w (CircuitRow.column "COL_CURR_PHASE_BEFORE") = 14 := by
      rcases which with rfl | rfl
      · exact (ExecutionRows.skipScope sel satisfied).2.2.1
      · exact (ExecutionRows.enterScope sel satisfied).2.2.1
    have eq := (congrArg (fun x : F => (x.val : Int)) fourteen).symm.trans phase
    revert eq; cases s.state.curr_cid_phase <;> decide
  obtain ⟨name, dict, tables, pre⟩ := ctx
  obtain ⟨nonToken, slot, limbs, stored, kind, identity, arguments⟩ := pre pending
  have hs := (ExecutionRows.searchStable which sel satisfied).trans stack
  have parents := BoundaryReplay.parentUnwritten sel (by rcases which with rfl | rfl <;> decide) replay
  have arena := (ExecutionRows.arenaStable (by rcases which with rfl | rfl <;> decide) sel satisfied).trans arenaLength
  have tablesOut := tablesKeep (by rcases which with rfl | rfl <;> decide)
    (by rcases which with rfl | rfl <;> decide) sel replay tables
  have dictOut := EffectDictionary.keep replay dict
  have frameAddr := ExecutionRows.readFrameAddress which sel satisfied
  change word w EffectFrame.frame = word w (CircuitRow.column "COL_CALL_SP_BEFORE") - 1 at frameAddr
  change word w (CircuitRow.column "COL_CALL_SP_BEFORE") = _ at stack
  rw [stack] at frameAddr
  have indexRead := EffectFrame.readIndex which sel replay
  rw [frameAddr, stored.1] at indexRead
  have indexEq : slot = EffectDictionary.slot w := Option.some.inj indexRead
  subst slot
  have nameEq := EffectDictionary.nameOfRow replay dict satisfied
    (ExecutionRows.lookupOn (Or.inr (Or.inr (Or.symm which))) sel satisfied)
  rw [nameEq] at identity
  obtain ⟨readParent, readReg⟩ := EffectMemory.searchReads which sel satisfied replay
  change m BoundaryReplay.effectScopeParentId [word w (CircuitRow.column "COL_EFFECT_HEAD_BEFORE")] = _ at readParent
  change m 12 [word w (CircuitRow.column "COL_EFFECT_HEAD_BEFORE"),EffectDictionary.slot w] = _ at readReg
  change word w (CircuitRow.column "COL_EFFECT_HEAD_BEFORE") = _ at head
  rw [head] at readParent readReg
  cases visible : s.state.effect_head with
  | none => simp [visible, headCode, nullHead] at readParent
  | some i =>
    rw [visible] at readParent readReg
    obtain ⟨lo, bound, parent⟩ := parentMap _ _ readParent
    let j := i.toNat
    have ji : (j : Int) = i := Int.toNat_of_nonneg lo
    have small : j < s.state.effect_arena.length := by unfold Quint.List.length at bound; omega
    let node := s.state.effect_arena[j]
    have atNode : s.state.effect_arena[j]? = some node := List.getElem?_eq_getElem small
    have nth : Quint.List.nth s.state.effect_arena i = node := by
      simp only [Quint.List.nth, show ¬i < 0 by omega, ↓reduceIte, List.getD_eq_getElem?_getD]
      change s.state.effect_arena[j]?.getD default = node
      rw [atNode]; rfl
    have member := tables.registration j (EffectDictionary.slot w) _ (by simpa [ji, headCode] using readReg)
    simp only [registeredAt, atNode, Option.some.injEq, exists_eq_left', nameEq] at member
    rcases which with rfl | rfl
    · have allowed : Allowed ⟨⟩ s .SkipEffectHandler := by
        cases hc : s.state.curr <;> simp_all [Allowed, action_allowed, FieldRepresentation.get, getFrom]
      have absent : EffectOperands.effect w ∉ node.effects := by simpa using member.symm
      refine ⟨afterSkip s i, ⟨.skip_effect_handler_7, sel.active, skipStep s i _ allowed kind identity visible (nth ▸ absent)⟩,
        ?_, rfl⟩
      constructor <;> try first | rw [registersOut] | rw [parents]
      · rfl
      · exact ht
      · exact (ExecutionRows.rowCurrPreserved (by decide) sel satisfied).trans curr
      · rw [show (afterSkip s i).state.curr_cid_phase = .EffectHandlerPending from pending]
        exact congrArg (fun x : F => (x.val : Int)) (ExecutionRows.skipScope sel satisfied).2.2.2
      · exact hs
      · exact parent
      · exact (ExecutionRows.skipDepth sel satisfied).trans depth
      · exact arena
      · exact nullHead
      · exact parentMap
      · exact ⟨name, dictOut, tablesOut, fun _ => ⟨nonToken, EffectDictionary.slot w, limbs,
          EffectFrame.keep (by decide) sel replay stored, kind, nameEq ▸ identity, arguments⟩⟩
      · exact fun h => (h pending).elim
      · exact tokenDepth
    · have allowed : Allowed ⟨⟩ s .EnterEffectHandler := by
        cases hc : s.state.curr <;> simp_all [Allowed, action_allowed, FieldRepresentation.get, getFrom]
      have present : EffectOperands.effect w ∈ node.effects := member.mp (by decide)
      obtain ⟨ownerRead, frameRead⟩ := EffectMemory.enterReads sel replay
      change m 10 [word w (CircuitRow.column "COL_EFFECT_HEAD_BEFORE")] = _ at ownerRead
      change m 11 [word w (CircuitRow.column "COL_EFFECT_HEAD_BEFORE")] = _ at frameRead
      obtain ⟨owners, ids⟩ := tables.metadata j node atNode
      have owner := owners _ (by simpa [ji, head, visible, headCode] using ownerRead)
      have frame := ids _ (by simpa [ji, head, visible, headCode] using frameRead)
      have argLimb (n : Fin 8) : limbs n = word w (EffectOperands.limb n) := by
        have read := EffectFrame.readArgs sel satisfied replay n
        rw [frameAddr, stored.2] at read
        exact Option.some.inj read
      have args : («utils::last» s.state.call_stack).expected_arguments = EffectOperands.arguments w := by
        rw [arguments, EffectOperands.argumentsFromLimbs satisfied]
        unfold EffectOperands.decodeArguments
        apply List.map_congr_left
        intro n hn
        have bound := List.mem_range.mp hn
        rw [argLimb ⟨2*n, by omega⟩, argLimb ⟨2*n+1, by omega⟩]
      let id := frameOperand w
      let t := afterEnter s i id (EffectOperands.effect w) (EffectOperands.arguments w)
      refine ⟨t, ⟨.enter_effect_handler_10, ⟨sel.active, rfl, rfl, rfl⟩,
        enterStep s i id _ _ allowed (EffectOperands.validArguments satisfied) kind identity args visible
          (nth ▸ present) (nth ▸ frame.symm)⟩, ?_, rfl⟩
      constructor <;> try first | rw [registersOut] | rw [parents]
      · rfl
      · exact ht
      · change word w (CircuitRow.column "COL_CURR_AFTER") = coroutineCode (Quint.List.nth s.state.effect_arena i).owner
        rw [nth]; exact (ExecutionRows.transferTarget (Or.inr rfl) sel satisfied).trans owner
      · exact congrArg (fun x : F => (x.val : Int)) (ExecutionRows.enterScope sel satisfied).2.2.2.1
      · exact hs
      · exact parent
      · exact congrArg (fun x : F => (x.val : Int)) (ExecutionRows.enterScope sel satisfied).2.2.2.2
      · exact arena
      · exact nullHead
      · exact parentMap
      · exact ⟨name, dictOut, tablesOut, fun h => by cases h⟩
      · exact fun _ => LocalScopes.base _ _
      · exact fun _ _ => rfl

private theorem advanceCovered {w m f s} (op : ExecutionRows.Opcode) (th : BaseTheory)
    (sel : ExecutionRows.Selected op w)
    (satisfied : circuit.Sat w) (replay : Replay m (circuit.events w) f)
    (rep : Represents (circuit.stateIn w) m s)
    (member : circuit.env w assertSignedBySelector = 1 → requestedSigner w ∈ s.state.tx_signers) :
    ∃ t, MatchingStep th w s t ∧ Represents (circuit.stateOut w) f t ∧ t.state.tx_signers = s.state.tx_signers := by
  cases op with
  | assertSignedBy => exact advance th (op := .assertSignedBy) sel satisfied replay rep (fun _ => member sel.active)
  | popEffectHandlerFrame => exact advance th (op := .popEffectHandlerFrame) sel satisfied replay rep (by simp)
  | pushEffectHandlerFrame => exact advance th (op := .pushEffectHandlerFrame) sel satisfied replay rep (by simp)
  | addEffectHandler => exact advance th (op := .addEffectHandler) sel satisfied replay rep (by simp)
  | skipEffectHandler => exact advanceSearch th (Or.inl rfl) sel satisfied replay rep
  | enterEffectHandler => exact advanceSearch th (Or.inr rfl) sel satisfied replay rep
  | raiseEffect =>
    change ExecutionRows.Selected .raiseEffect w at sel
    obtain ⟨_, tx, curr, phase, stack, head, depth, arenaLength, nullHead, parentMap, ctx, path, tokenDepth⟩ := rep
    rw [registersIn] at tx curr phase stack head depth arenaLength
    have running := ExecutionRows.rowRunning sel satisfied
    have txPhase : s.state.tx_phase = .Running := by
      have eq := running.1.symm.trans tx
      revert eq
      cases s.state.tx_phase <;> decide
    have nonempty : 0 < Quint.List.length s.state.call_stack := stack ▸ ExecutionRows.rowStackPositive sel satisfied
    have nonToken (i : Int) (hc : s.state.curr = .Token i) : False := by
      rw [hc] at curr
      exact ExecutionRows.eventOwnerNotToken (Or.inr rfl) sel satisfied i curr
    have live : s.state.curr_cid_phase = .Executing ∨ s.state.curr_cid_phase = .ConstructorExecuting ∨
        s.state.curr_cid_phase = .EffectHandlerExecuting := by
      have vals := ExecutionRows.raisePhase sel satisfied
      change word w (CircuitRow.column "COL_CURR_PHASE_BEFORE") = _ at phase
      change word w (CircuitRow.column "COL_CURR_PHASE_BEFORE") = 0 ∨ word w (CircuitRow.column "COL_CURR_PHASE_BEFORE") = 1 ∨ word w (CircuitRow.column "COL_CURR_PHASE_BEFORE") = 4 ∨ word w (CircuitRow.column "COL_CURR_PHASE_BEFORE") = 5 at vals
      simp only [phase] at vals
      revert vals
      cases s.state.curr_cid_phase <;> decide
    have allowed : Allowed ⟨⟩ s .RaiseEffect := by
      rcases live with h | h | h <;> cases hc : s.state.curr <;>
        simp_all [Allowed, action_allowed, FieldRepresentation.get, getFrom]
    let t := afterRaise s (EffectOperands.effect w) (EffectOperands.arguments w)
    refine ⟨t, ⟨.raise_effect, ⟨sel.active, rfl, rfl⟩, raiseStep _ _ _ allowed (EffectOperands.validArguments satisfied)⟩, ?_, rfl⟩
    have stable := ExecutionRows.raiseHeadDepth sel satisfied
    have parents := BoundaryReplay.parentUnwritten sel (by decide) replay
    constructor <;> try first | rw [registersOut] | rw [parents]
    · rfl
    · exact running.2.trans (running.1.symm.trans tx)
    · exact (ExecutionRows.transferTarget (Or.inl rfl) sel satisfied).trans ((ExecutionRows.raiseFrame sel satisfied).2.2.trans curr)
    · exact congrArg (fun x : F => (x.val : Int)) (ExecutionRows.raiseFrame sel satisfied).2.1
    · change word w (CircuitRow.column "COL_CALL_SP_AFTER") = _
      simpa [t, afterRaise, Quint.List.length] using (ExecutionRows.raiseStack sel satisfied).trans (congrArg (·+1) stack)
    · exact stable.1.trans head
    · exact stable.2.trans depth
    · exact (ExecutionRows.arenaStable (by decide) sel satisfied).trans arenaLength
    · exact nullHead
    · exact parentMap
    · exact contextRaise sel satisfied replay ctx nonToken stack
    · exact fun h => (h rfl).elim
    · exact tokenDepth

private theorem walk (th : BaseTheory) (rows : List circuit.Assignment)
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
    have sel := ExecutionRows.selectedOfActive (op := op) satRow active
    obtain ⟨mid, replayRow, replayTail⟩ := BoundaryReplay.split (xs := circuit.events w) replay
    obtain ⟨t, step, repOut, signers⟩ := advanceCovered op th sel satRow replayRow rep (members w List.mem_cons_self)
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

/-- Forward simulation for any supported sequence of signer and effect rows, from a represented
input and transaction signer preload to a represented output. The caller supplies
neither abstract intermediate states nor per-row semantic guards. -/
theorem traceRefinement {input output initial final rows} (th : BaseTheory) (s : SpecState)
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
theorem segmentRefinement {input output initial final} (th : BaseTheory) (prior : List circuit.Assignment)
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
