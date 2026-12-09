import StarstreamCircuit.Encoding
import EffectActions
import SignerBridge
import EffectMemory
import EffectPath
import DispatchContext

open Veil StarstreamCircuit lean_bridge
open NightstreamFPrime.Spec.Nebula.MemoryTrace (MemoryState Replay)
open CircuitRow (word)
open SignerROM (assertSignedBySelector requestedSigner)
open SignerBridge (Preloaded signerMember)
open NightstreamFPrime.Spec (F)
open PopEffectHandlerFrame (popEffectHandlerFrameSelector effectDepthBefore effectDepthAfter)

namespace TraceRefinement

set_option maxRecDepth 8192

/-- A signer step records the requested signer ID while preserving the Starstream state. -/
private theorem assertSignedByStep {events : EventSet} {w : circuit.Assignment}
    (s : SpecState) (allowed : Allowed s .AssertSignedBy)
    (hk : requestedSigner w ∈ s.state.tx_signers)
    (available : lean_bridge.Event.AssertSignedByEvent (requestedSigner w) ∈ events) :
    BridgeStep events s .take_assert_signed_by { s with last_event := .AssertSignedByEvent (requestedSigner w) } := by
  simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_assert_signed_by.ext.derived_eq,
    take_assert_signed_by.ext.tr]
  exact ⟨.AssertSignedByEvent (requestedSigner w), available, rfl, allowed, hk, rfl⟩

def afterPop (w : circuit.Assignment) (s : SpecState) (head : Int) : SpecState :=
  { last_event := .PopEffectHandlerFrameEvent, state := { s.state with
      effect_head := (Quint.List.nth s.state.effect_arena head).parent
      effect_local_depth := word w effectDepthAfter } }

/-- Match the exported depth update to the state-changing Quint action. -/
private theorem popEffectHandlerFrameStep {events : EventSet} (w : circuit.Assignment) (satisfied : circuit.Sat w)
    (selected : circuit.env w popEffectHandlerFrameSelector = 1) (s : SpecState)
    (allowed : Allowed s .PopEffectHandlerFrame) (head : Int)
    (present : s.state.effect_head = some head) (positive : 0 < s.state.effect_local_depth)
    (depth : s.state.effect_local_depth = word w effectDepthBefore)
    (available : lean_bridge.Event.PopEffectHandlerFrameEvent ∈ events) :
    BridgeStep events s .take_pop_effect_handler_frame_2 (afterPop w s head) := by
  have decrement := PopEffectHandlerFrame.depthDecrement w satisfied selected (depth ▸ positive)
  simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_pop_effect_handler_frame_2.ext.derived_eq,
    take_pop_effect_handler_frame_2.ext.tr]
  refine ⟨.PopEffectHandlerFrameEvent, available, rfl, allowed, positive, ?_, ?_⟩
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

def rowEvent (w : circuit.Assignment) : ExecutionRows.Opcode → lean_bridge.Event
  | .assertSignedBy => .AssertSignedByEvent (requestedSigner w)
  | .popEffectHandlerFrame => .PopEffectHandlerFrameEvent
  | .pushEffectHandlerFrame => .PushEffectHandlerFrameEvent (EffectOperands.frameId w)
  | .addEffectHandler => .AddEffectHandlerEvent (EffectOperands.effect w)
  | .raiseEffect => .RaiseEffectEvent { effect := EffectOperands.effect w, arguments := EffectOperands.arguments w }
  | .skipEffectHandler => .SkipEffectHandlerEvent
  | .enterEffectHandler => .EnterEffectHandlerEvent {
      frame_id := EffectOperands.frameId w, effect := EffectOperands.effect w, arguments := EffectOperands.arguments w }

def MatchesEvent (w : circuit.Assignment) (event : lean_bridge.Event) : Prop :=
  ∃ op : ExecutionRows.Opcode, circuit.env w op.selector = 1 ∧ rowEvent w op = event

private def supportedOpcodes : List ExecutionRows.Opcode :=
  [.assertSignedBy, .popEffectHandlerFrame, .pushEffectHandlerFrame, .addEffectHandler,
   .raiseEffect, .skipEffectHandler, .enterEffectHandler]

/-- The finite alphabet supplied once to the Quint module for the entire segment. -/
def traceEvents (rows : List circuit.Assignment) : EventSet :=
  Quint.Set.ofList (rows.flatMap fun w =>
    (supportedOpcodes.filter fun op => circuit.env w op.selector == 1).map (rowEvent w))

private def RowAvailable (events : EventSet) (w : circuit.Assignment) : Prop :=
  ∀ op : ExecutionRows.Opcode, circuit.env w op.selector = 1 → rowEvent w op ∈ events

private theorem traceEvents_available {rows w} (hw : w ∈ rows) : RowAvailable (traceEvents rows) w := by
  intro op active
  apply (Quint.Set.mem_ofList _ _).2
  exact List.mem_flatMap.mpr ⟨w, hw, List.mem_map.mpr ⟨op, List.mem_filter.mpr
    ⟨by cases op <;> decide, by simp [active]⟩, rfl⟩⟩

/-- Observe the event recorded by the selected branch of the imported Quint step. -/
def eventSystem (events : EventSet) : RelationalTransitionSystem (Theory events) SpecState lean_bridge.Event where
  assumptions := (relationalTransitionSystem events).assumptions
  init := (relationalTransitionSystem events).init
  tr := fun th s event t => t.last_event = event ∧ ∃ branch, (relationalTransitionSystem events).tr th s branch t

/-- Which event constructor each branch of the imported `take` action consumes. Veil splits
`take` into one label per reachable arm of the Quint actions; the bare `take` label is the
`Start` arm, which never fires. -/
def Takes {events : EventSet} : Label events → lean_bridge.Event → Prop
  | .take_assert_signed_by, .AssertSignedByEvent _ => True
  | .take_pop_effect_handler_frame_2, .PopEffectHandlerFrameEvent => True
  | .take_pop_effect_handler_frame_3, .PopEffectHandlerFrameEvent => True
  | .take_push_effect_handler_frame, .PushEffectHandlerFrameEvent _ => True
  | .take_add_effect_handler_5, .AddEffectHandlerEvent _ => True
  | .take_add_effect_handler_6, .AddEffectHandlerEvent _ => True
  | .take_raise_effect, .RaiseEffectEvent _ => True
  | .take_skip_effect_handler_8, .SkipEffectHandlerEvent => True
  | .take_skip_effect_handler_9, .SkipEffectHandlerEvent => True
  | .take_skip_effect_handler_10, .SkipEffectHandlerEvent => True
  | .take_enter_effect_handler_11, .EnterEffectHandlerEvent _ => True
  | .take_enter_effect_handler_12, .EnterEffectHandlerEvent _ => True
  | _, _ => False

-- Every live arm is `∃ event ∈ events, <constructor test> ∧ … ∧ <next state> = t`.
local macro "recorded" h:ident t:ident : tactic =>
  `(tactic| first
    | exact absurd trivial $h
    | (obtain ⟨x, mem, kind, rest⟩ := $h
       have last : ($t : SpecState).last_event = x := by
         iterate 12 (try (replace rest := And.right rest))
         rw [← rest]; rfl
       rw [last]
       refine ⟨mem, ?_⟩
       cases x <;> first | trivial | cases kind))

/-- Any step of the imported system records the event it consumed: the new `last_event` is drawn
from `events` and has the constructor of the branch taken. `eventSystem` relies on this to label
a step by `last_event` without naming the branch. -/
theorem branchRecordsEvent {events : EventSet} {s t : SpecState} {branch : Label events}
    (h : BridgeStep events s branch t) : t.last_event ∈ events ∧ Takes branch t.last_event := by
  cases branch
  case take =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take.ext.derived_eq, take.ext.tr] at h
    recorded h t
  case take_assert_signed_by =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_assert_signed_by.ext.derived_eq, take_assert_signed_by.ext.tr] at h
    recorded h t
  case take_pop_effect_handler_frame_2 =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_pop_effect_handler_frame_2.ext.derived_eq, take_pop_effect_handler_frame_2.ext.tr] at h
    recorded h t
  case take_pop_effect_handler_frame_3 =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_pop_effect_handler_frame_3.ext.derived_eq, take_pop_effect_handler_frame_3.ext.tr] at h
    recorded h t
  case take_push_effect_handler_frame =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_push_effect_handler_frame.ext.derived_eq, take_push_effect_handler_frame.ext.tr] at h
    recorded h t
  case take_add_effect_handler_5 =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_add_effect_handler_5.ext.derived_eq, take_add_effect_handler_5.ext.tr] at h
    recorded h t
  case take_add_effect_handler_6 =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_add_effect_handler_6.ext.derived_eq, take_add_effect_handler_6.ext.tr] at h
    recorded h t
  case take_raise_effect =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_raise_effect.ext.derived_eq, take_raise_effect.ext.tr] at h
    recorded h t
  case take_skip_effect_handler_8 =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_skip_effect_handler_8.ext.derived_eq, take_skip_effect_handler_8.ext.tr] at h
    recorded h t
  case take_skip_effect_handler_9 =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_skip_effect_handler_9.ext.derived_eq, take_skip_effect_handler_9.ext.tr] at h
    recorded h t
  case take_skip_effect_handler_10 =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_skip_effect_handler_10.ext.derived_eq, take_skip_effect_handler_10.ext.tr] at h
    recorded h t
  case take_enter_effect_handler_11 =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_enter_effect_handler_11.ext.derived_eq, take_enter_effect_handler_11.ext.tr] at h
    recorded h t
  case take_enter_effect_handler_12 =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_enter_effect_handler_12.ext.derived_eq, take_enter_effect_handler_12.ext.tr] at h
    recorded h t

def MatchingStep (events : EventSet) (w : circuit.Assignment) (s t : SpecState) : Prop :=
  MatchesEvent w t.last_event ∧ (eventSystem events).tr ⟨⟩ s t.last_event t

private theorem matchingStepOfBranch {events w s t branch} (op : ExecutionRows.Opcode)
    (active : circuit.env w op.selector = 1) (observed : rowEvent w op = t.last_event)
    (step : BridgeStep events s branch t) : MatchingStep events w s t :=
  ⟨⟨op, active, observed⟩, rfl, branch, step⟩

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
  methods : Int

def registers (carried : List F) : Registers :=
  let columns := (circuit.continuity.flatMap (·.links)).map Prod.snd
  let read (name : String) : Int := (carried[columns.idxOf (CircuitRow.column name)]!).val
  ⟨read "COL_TX_PHASE_BEFORE", read "COL_CURR_BEFORE", read "COL_CURR_PHASE_BEFORE",
   read "COL_CALL_SP_BEFORE", read "COL_EFFECT_HEAD_BEFORE", read "COL_EFFECT_DEPTH_BEFORE", read "COL_EFFECT_ARENA_LEN_BEFORE",
   read "COL_METHOD_DICTIONARY_LEN_BEFORE"⟩

private def rowRegisters (w : circuit.Assignment) (side : String) : Registers :=
  let read (name : String) := word w (CircuitRow.column (name ++ side))
  ⟨read "COL_TX_PHASE", read "COL_CURR", read "COL_CURR_PHASE", read "COL_CALL_SP",
   read "COL_EFFECT_HEAD", read "COL_EFFECT_DEPTH", read "COL_EFFECT_ARENA_LEN",
   read "COL_METHOD_DICTIONARY_LEN"⟩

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

/-- Relates a circuit boundary to a Quint state for signer checks, scope mutations and effect dispatch.
Scope metadata describes allocated nodes. For each valid method slot, registration agrees with
set membership, including at future node IDs where the effect is still unregistered. -/
structure Represents (carried : List F) (memory : MemoryState) (s : SpecState) : Prop where
  size : carried.length = (circuit.continuity.flatMap (·.links)).length
  txPhase : (registers carried).txPhase = txPhaseCode s.state.tx_phase
  curr : (registers carried).curr = coroutineCode s.state.curr
  currPhase : (registers carried).currPhase = phaseCode s.state.curr_cid_phase
  stack : (registers carried).stackLength = Quint.List.length s.state.call_stack
  head : (registers carried).head = headCode s.state.effect_head
  depth : (registers carried).depth = s.state.effect_local_depth
  arenaLength : (registers carried).arenaLength = Quint.List.length s.state.effect_arena
  parents : ∀ (i : Nat) (node : EffectScope), s.state.effect_arena[i]? = some node →
    ∀ v, memory ScopeMemory.parent [(i : Int)+1] = some v → v = headCode node.parent
  links : ArenaLinks s.state.effect_arena s.state.effect_head
  dispatch : DispatchContext coroutineCode (registers carried).methods memory s
  localScopes : s.state.curr_cid_phase ≠ .EffectHandlerPending → LocalScopes s.state.effect_arena s.state.effect_head s.state.effect_local_depth
  tokenDepth : ∀ i, s.state.curr = .Token i → s.state.effect_local_depth = 0

private def quintOpcode : ExecutionRows.GuestOpcode → Opcode
  | .assertSignedBy => .AssertSignedBy
  | .popEffectHandlerFrame => .PopEffectHandlerFrame
  | .pushEffectHandlerFrame => .PushEffectHandlerFrame
  | .addEffectHandler => .AddEffectHandler

private theorem guardOfBoundary {w op m s} (sel : ExecutionRows.GuestSelected op w)
    (satisfied : circuit.Sat w) (rep : Represents (circuit.stateIn w) m s) :
    Allowed s (quintOpcode op) := by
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
  rcases live with h | h | h | h <;> cases hc : s.state.curr <;> cases op <;>
    simp_all [Allowed, quintOpcode, action_allowed, guest_executing, FieldRepresentation.get, getFrom]

/-- One accepted row constructs its abstract successor from its input boundary. -/
private theorem advance {events : EventSet} {w op m f s} (sel : ExecutionRows.GuestSelected op w)
    (satisfied : circuit.Sat w) (replay : Replay m (circuit.events w) f)
    (rep : Represents (circuit.stateIn w) m s) (available : RowAvailable events w)
    (membership : op = .assertSignedBy → requestedSigner w ∈ s.state.tx_signers) :
    ∃ t : SpecState, MatchingStep events w s t ∧
      Represents (circuit.stateOut w) f t ∧ t.state.tx_signers = s.state.tx_signers := by
  have allowed := guardOfBoundary sel satisfied rep
  obtain ⟨_, tx, curr, phase, stack, head, depth, arenaLength, parentMap, links, ctx, localScopes, tokenDepth⟩ := rep
  rw [registersIn] at tx curr phase stack head depth arenaLength ctx
  replace ctx : DispatchContext coroutineCode (EffectDictionary.length w) m s := ctx
  have methods := EffectDictionary.lengthPreserved satisfied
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
      matchingStepOfBranch .assertSignedBy sel.active rfl
        (assertSignedByStep s allowed (membership rfl) (available _ sel.active)), ?_, rfl⟩
    constructor <;> try first | rw [registersOut] | rw [parents]
    exacts [rfl, ht, hc, hp, hs, (ExecutionRows.signerHead sel satisfied).trans head,
      (ExecutionRows.signerDepth sel satisfied).trans depth, arena, parentMap, links,
      .cast methods (contextKeepGuest (by decide) (by decide) sel replay ctx rfl guest), localScopes, tokenDepth]
  | popEffectHandlerFrame =>
    have parents := BoundaryReplay.parentPreserved sel (by decide) replay
    have arena := (ExecutionRows.arenaStable (by decide) sel satisfied).trans arenaLength
    have read := BoundaryReplay.popReadsParent sel satisfied replay
    change word w (CircuitRow.column "COL_EFFECT_HEAD_BEFORE") = _ at head
    rw [head] at read
    have positive := ExecutionRows.popDepthPositive sel satisfied
    change word w effectDepthBefore = _ at depth
    have pos : 0 < s.state.effect_local_depth := depth ▸ positive
    -- A positive local depth names an allocated head; memory need not say so.
    obtain ⟨n, he, small⟩ := path.positive pos
    let i : Int := n
    let node := s.state.effect_arena[n]
    have atNode : s.state.effect_arena[n]? = some node := List.getElem?_eq_getElem small
    have nth : Quint.List.nth s.state.effect_arena i = node := by
      simp [i, Quint.List.nth, List.getD_eq_getElem?_getD, atNode, show ¬(n : Int) < 0 by omega]
    rw [he] at read
    have parent : word w (CircuitRow.column "COL_EFFECT_HEAD_AFTER") =
        headCode (Quint.List.nth s.state.effect_arena i).parent := by
      rw [nth]; exact parentMap n node atNode _ read
    refine ⟨afterPop w s i, matchingStepOfBranch .popEffectHandlerFrame sel.active rfl
        (popEffectHandlerFrameStep w satisfied sel.active s allowed i he pos depth.symm (available _ sel.active)), ?_, rfl⟩
    have rest := LocalScopes.pop (he ▸ path) pos
    have stepDepth := PopEffectHandlerFrame.depthDecrement w satisfied sel.active positive
    rw [depth] at stepDepth
    have linksOut : ArenaLinks s.state.effect_arena (Quint.List.nth s.state.effect_arena i).parent := by
      rw [nth]; exact links.parent atNode
    constructor <;> try first | rw [registersOut] | rw [parents]
    exacts [rfl, ht, hc, hp, hs, parent, rfl, arena, parentMap, linksOut,
      .cast methods (contextKeepGuest (by decide) (by decide) sel replay ctx rfl guest),
      fun _ => by simpa only [afterPop, stepDepth] using rest, fun j hj => False.elim
        ((ne_of_gt pos) (tokenDepth j hj))]
  | pushEffectHandlerFrame =>
    let id := EffectOperands.frameId w
    have bound := ExecutionRows.frameBound satisfied
    have range : «starstream::is_u32» id = true := by
      simp [«starstream::is_u32», Quint.Int.pow, id, EffectOperands.frameId, word]
      exact_mod_cast bound
    have written := EffectMemory.pushWrites sel replay (0 : Fin 3)
    change ∀ a, f ScopeMemory.parent a =
      if a = [word w (CircuitRow.column "COL_EFFECT_ARENA_LEN_AFTER")] then
        some (word w (CircuitRow.column "COL_EFFECT_HEAD_BEFORE")) else m ScopeMemory.parent a at written
    have alloc := ExecutionRows.pushArena sel satisfied
    change word w (CircuitRow.column "COL_EFFECT_ARENA_LEN_BEFORE") = _ at arenaLength
    rw [arenaLength] at alloc
    change word w (CircuitRow.column "COL_EFFECT_HEAD_BEFORE") = _ at head
    simp only [alloc, head] at written
    have len : 0 ≤ Quint.List.length s.state.effect_arena := by simp [Quint.List.length]
    have nonToken (i : Int) (isToken : s.state.curr = .Token i) : False := by
      rw [isToken] at curr
      exact ExecutionRows.eventOwnerNotToken (Or.inl rfl) sel satisfied i curr
    refine ⟨afterPush s id, matchingStepOfBranch .pushEffectHandlerFrame sel.active rfl
        (pushStep s id allowed range (available _ sel.active)), ?_, rfl⟩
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
    · intro i node lookup v hv
      rw [written] at hv
      by_cases old : i < s.state.effect_arena.length
      · have before : s.state.effect_arena[i]? = some node := by
          simpa [afterPush, List.getElem?_append_left old] using lookup
        have other : (i : Int) ≠ Quint.List.length s.state.effect_arena := by
          simp [Quint.List.length]; omega
        simp only [List.cons.injEq, add_left_inj, and_true, other, ↓reduceIte] at hv
        exact parentMap i node before v hv
      · have bound := (List.getElem?_eq_some_iff.mp lookup).choose
        have fresh : i = s.state.effect_arena.length := by
          simp [afterPush] at bound; omega
        subst i
        have new : node.parent = s.state.effect_head := by
          have last : (afterPush s id).state.effect_arena[s.state.effect_arena.length]? = some {
              parent := s.state.effect_head, owner := s.state.curr, frame_id := id,
              effects := Quint.Set.ofList [] } := by simp [afterPush]
          rw [last] at lookup
          rw [← Option.some.inj lookup]
        simp only [Quint.List.length, ↓reduceIte] at hv
        rw [new]
        exact (Option.some.inj hv).symm
    · exact links.allocate id
    · exact .cast methods (contextPush sel replay ctx guest alloc curr)
    · exact fun _ => path.allocate id
    · exact fun i hi => False.elim (nonToken i hi)
  | addEffectHandler =>
    have facts := ExecutionRows.addScope sel satisfied
    have pos : 0 < s.state.effect_local_depth := depth ▸ facts.1
    obtain ⟨i, hi, valid⟩ := path.positive pos
    let effect := EffectOperands.effect w
    have parents := BoundaryReplay.parentPreserved sel (by decide) replay
    have arena := (ExecutionRows.arenaStable (by decide) sel satisfied).trans arenaLength
    refine ⟨afterAdd s i effect, matchingStepOfBranch .addEffectHandler sel.active rfl
        (addStep s i effect allowed pos hi (available _ sel.active)), ?_, rfl⟩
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
    · intro j node lookup v hv
      by_cases same : j = i
      · subst j
        have old : Quint.List.nth s.state.effect_arena (i : Int) = s.state.effect_arena[i] := by
          simp [Quint.List.nth, List.getD_eq_getElem?_getD, valid, show ¬(i : Int) < 0 by omega]
        have eq : node.parent = s.state.effect_arena[i].parent := by
          have updated : (afterAdd s i effect).state.effect_arena[i]? = some { s.state.effect_arena[i] with
              effects := «utils::insert» s.state.effect_arena[i].effects effect } := by
            simp [afterAdd, Quint.List.replaceAt, valid, old]
          rw [updated] at lookup
          rw [← Option.some.inj lookup]
        rw [eq]
        exact parentMap i _ (List.getElem?_eq_getElem valid) v hv
      · exact parentMap j node (by
          simpa [afterAdd, Quint.List.replaceAt, List.getElem?_set, same, Ne.symm same] using lookup) v hv
    · exact links.register i effect
    · change word w (CircuitRow.column "COL_EFFECT_HEAD_BEFORE") = _ at head
      exact .cast methods (contextAdd sel satisfied replay ctx guest i valid (by simpa only [hi, headCode] using head))
    · exact fun _ => path.register i effect
    · exact tokenDepth

def Supported (w : circuit.Assignment) : Prop :=
  ∃ op : ExecutionRows.Opcode, circuit.env w op.selector = 1

private theorem advanceSearch {events : EventSet} {op w m f s}
    (which : op = .skipEffectHandler ∨ op = .enterEffectHandler) (sel : ExecutionRows.Selected op w)
    (satisfied : circuit.Sat w) (replay : Replay m (circuit.events w) f) (rep : Represents (circuit.stateIn w) m s) (available : RowAvailable events w) :
    ∃ t, MatchingStep events w s t ∧ Represents (circuit.stateOut w) f t ∧ t.state.tx_signers = s.state.tx_signers := by
  obtain ⟨_, tx, curr, phase, stack, head, depth, arenaLength, parentMap, links, ctx, _, tokenDepth⟩ := rep
  rw [registersIn] at tx curr phase stack head depth arenaLength ctx
  replace ctx : DispatchContext coroutineCode (EffectDictionary.length w) m s := ctx
  have methods := EffectDictionary.lengthPreserved satisfied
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
  have lookup := ExecutionRows.lookupOn (Or.inr (Or.inr (Or.symm which))) sel satisfied
  have slotIn := EffectDictionary.slotBound satisfied lookup
  have nameEq := EffectDictionary.nameOfRow replay dict satisfied lookup
  rw [nameEq] at identity
  obtain ⟨readParent, readReg⟩ := EffectMemory.searchReads which sel satisfied replay
  change m ScopeMemory.parent [word w (CircuitRow.column "COL_EFFECT_HEAD_BEFORE")] = _ at readParent
  change m ScopeMemory.registered [word w (CircuitRow.column "COL_EFFECT_HEAD_BEFORE"),EffectDictionary.slot w] = _ at readReg
  change word w (CircuitRow.column "COL_EFFECT_HEAD_BEFORE") = _ at head
  -- The circuit's inverse witness, not the contents of memory, excludes an exhausted search.
  have candidate := ExecutionRows.searchHeadPositive which sel satisfied
  change 0 < word w (CircuitRow.column "COL_EFFECT_HEAD_BEFORE") at candidate
  rw [head] at readParent readReg candidate
  cases visible : s.state.effect_head with
  | none => simp [visible, headCode] at candidate
  | some i =>
    rw [visible] at readParent readReg
    obtain ⟨lo, bound⟩ := links.visible i visible
    let j := i.toNat
    have ji : (j : Int) = i := Int.toNat_of_nonneg lo
    have small : j < s.state.effect_arena.length := by omega
    let node := s.state.effect_arena[j]
    have atNode : s.state.effect_arena[j]? = some node := List.getElem?_eq_getElem small
    have nth : Quint.List.nth s.state.effect_arena i = node := by
      simp only [Quint.List.nth, show ¬i < 0 by omega, ↓reduceIte, List.getD_eq_getElem?_getD]
      change s.state.effect_arena[j]?.getD default = node
      rw [atNode]; rfl
    have parent : word w (CircuitRow.column "COL_EFFECT_HEAD_AFTER") =
        headCode (Quint.List.nth s.state.effect_arena i).parent := by
      rw [nth]; exact parentMap j node atNode _ (by simpa [ji, headCode] using readParent)
    have linksOut : ArenaLinks s.state.effect_arena (Quint.List.nth s.state.effect_arena i).parent := by
      rw [nth]; exact links.parent atNode
    have member := tables.registration j (EffectDictionary.slot w) _ slotIn.1 slotIn.2
      (by simpa [ji, headCode] using readReg)
    simp only [registeredAt, atNode, Option.some.injEq, exists_eq_left', nameEq] at member
    rcases which with rfl | rfl
    · have allowed : Allowed s .SkipEffectHandler := by
        cases hc : s.state.curr <;> simp_all [Allowed, action_allowed, FieldRepresentation.get, getFrom]
      have absent : EffectOperands.effect w ∉ node.effects := by simpa using member.symm
      refine ⟨afterSkip s i, matchingStepOfBranch .skipEffectHandler sel.active rfl
        (skipStep s i _ allowed kind identity visible (nth ▸ absent) (available _ sel.active)),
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
      · exact parentMap
      · exact linksOut
      · exact .cast methods ⟨name, dictOut, tablesOut, fun _ => ⟨nonToken, EffectDictionary.slot w, limbs,
          EffectFrame.keep (by decide) sel replay stored, kind, nameEq ▸ identity, arguments⟩⟩
      · exact fun h => (h pending).elim
      · exact tokenDepth
    · have allowed : Allowed s .EnterEffectHandler := by
        cases hc : s.state.curr <;> simp_all [Allowed, action_allowed, FieldRepresentation.get, getFrom]
      have present : EffectOperands.effect w ∈ node.effects := member.mp (by decide)
      obtain ⟨ownerRead, frameRead⟩ := EffectMemory.enterReads sel replay
      change m ScopeMemory.owner [word w (CircuitRow.column "COL_EFFECT_HEAD_BEFORE")] = _ at ownerRead
      change m ScopeMemory.frameId [word w (CircuitRow.column "COL_EFFECT_HEAD_BEFORE")] = _ at frameRead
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
      let id := EffectOperands.frameId w
      let t := afterEnter s i id (EffectOperands.effect w) (EffectOperands.arguments w)
      refine ⟨t, matchingStepOfBranch .enterEffectHandler sel.active rfl
        (enterStep s i id _ _ allowed (EffectOperands.validArguments satisfied) kind identity args visible
          (nth ▸ present) (nth ▸ frame.symm) (available _ sel.active)), ?_, rfl⟩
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
      · exact parentMap
      · exact linksOut
      · exact .cast methods ⟨name, dictOut, tablesOut, fun h => by cases h⟩
      · exact fun _ => LocalScopes.base _ _
      · exact fun _ _ => rfl

private theorem advanceCovered {events : EventSet} {w m f s} (op : ExecutionRows.Opcode)
    (sel : ExecutionRows.Selected op w)
    (satisfied : circuit.Sat w) (replay : Replay m (circuit.events w) f)
    (rep : Represents (circuit.stateIn w) m s) (available : RowAvailable events w)
    (member : circuit.env w assertSignedBySelector = 1 → requestedSigner w ∈ s.state.tx_signers) :
    ∃ t, MatchingStep events w s t ∧ Represents (circuit.stateOut w) f t ∧ t.state.tx_signers = s.state.tx_signers := by
  cases op with
  | assertSignedBy => exact advance (op := .assertSignedBy) sel satisfied replay rep available (fun _ => member sel.active)
  | popEffectHandlerFrame => exact advance (op := .popEffectHandlerFrame) sel satisfied replay rep available (by simp)
  | pushEffectHandlerFrame => exact advance (op := .pushEffectHandlerFrame) sel satisfied replay rep available (by simp)
  | addEffectHandler => exact advance (op := .addEffectHandler) sel satisfied replay rep available (by simp)
  | skipEffectHandler => exact advanceSearch (Or.inl rfl) sel satisfied replay rep available
  | enterEffectHandler => exact advanceSearch (Or.inr rfl) sel satisfied replay rep available
  | raiseEffect =>
    change ExecutionRows.Selected .raiseEffect w at sel
    obtain ⟨_, tx, curr, phase, stack, head, depth, arenaLength, parentMap, links, ctx, path, tokenDepth⟩ := rep
    rw [registersIn] at tx curr phase stack head depth arenaLength ctx
    replace ctx : DispatchContext coroutineCode (EffectDictionary.length w) m s := ctx
    have methods := EffectDictionary.lengthPreserved satisfied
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
    have allowed : Allowed s .RaiseEffect := by
      rcases live with h | h | h <;> cases hc : s.state.curr <;>
        simp_all [Allowed, action_allowed, FieldRepresentation.get, getFrom]
    let t := afterRaise s (EffectOperands.effect w) (EffectOperands.arguments w)
    refine ⟨t, matchingStepOfBranch .raiseEffect sel.active rfl
        (raiseStep _ _ _ allowed (EffectOperands.validArguments satisfied) (available _ sel.active)), ?_, rfl⟩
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
    · exact parentMap
    · exact links
    · exact .cast methods (contextRaise sel satisfied replay ctx nonToken stack)
    · exact fun h => (h rfl).elim
    · exact tokenDepth

private theorem walk {events : EventSet} (rows : List circuit.Assignment)
    {input output : List F} {m final : MemoryState} {s : SpecState}
    (firstRow : rows.head?.map circuit.stateIn = some input)
    (lastRow : rows.getLast?.map circuit.stateOut = some output)
    (chain : rows.IsChain (fun a b => circuit.stateOut a = circuit.stateIn b))
    (replay : Replay m (rows.flatMap circuit.events) final)
    (satisfied : ∀ w ∈ rows, circuit.Sat w)
    (supported : ∀ w ∈ rows, Supported w)
    (available : ∀ w ∈ rows, RowAvailable events w)
    (members : ∀ w ∈ rows, circuit.env w assertSignedBySelector = 1 → requestedSigner w ∈ s.state.tx_signers)
    (rep : Represents input m s) :
    ∃ t, Steps (MatchingStep events) s rows t ∧ Represents output final t ∧ t.state.tx_signers = s.state.tx_signers := by
  induction rows generalizing input m s with
  | nil => simp at firstRow
  | cons w ws ih =>
    simp only [List.head?_cons, Option.map_some, Option.some.injEq] at firstRow
    subst input
    obtain ⟨op, active⟩ := supported w List.mem_cons_self
    have satRow := satisfied w List.mem_cons_self
    have sel := ExecutionRows.selectedOfActive (op := op) satRow active
    obtain ⟨mid, replayRow, replayTail⟩ := BoundaryReplay.split (xs := circuit.events w) replay
    obtain ⟨t, step, repOut, signers⟩ := advanceCovered op sel satRow replayRow rep (available w List.mem_cons_self) (members w List.mem_cons_self)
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
        (fun z hz => available z (List.mem_cons_of_mem _ hz))
        (fun z hz active => signers ▸ members z (List.mem_cons_of_mem _ hz) active) (link ▸ repOut)
      exact ⟨u, .cons step steps, finalRep, finalSigners.trans signers⟩

/-- Forward simulation for any supported sequence of signer and effect rows, from a represented
input and transaction signer preload to a represented output. The caller supplies
neither abstract intermediate states nor per-row semantic guards. -/
theorem traceRefinement {input output initial final rows} (s : SpecState)
    (run : circuit.ValidRun input output initial final rows)
    (preload : Preloaded initial s.state.tx_signers)
    (rep : Represents input initial s)
    (supported : ∀ w ∈ rows, Supported w) :
    ∃ t, Steps (MatchingStep (traceEvents rows)) s rows t ∧ Represents output final t ∧ Preloaded final t.state.tx_signers := by
  obtain ⟨t, steps, boundary, sameSigners⟩ := walk rows run.1 run.2.1 run.2.2.2.1 (BoundaryReplay.replayRows.mpr run.2.2.2.2)
    (fun w hw => (run.2.2.1 w hw).1) supported
    (fun _ hw => traceEvents_available hw) (fun _ hw active => signerMember run hw active preload) rep
  exact ⟨t, steps, boundary, sameSigners ▸ SignerBridge.preloadPreserved (BoundaryReplay.replayRows.mpr run.2.2.2.2) preload⟩

/-- A supported segment may be surrounded by arbitrary opcodes. Its memory
boundaries are obtained from replay of the full run. -/
theorem segmentRefinement {input output initial final} (prior : List circuit.Assignment)
    (w : circuit.Assignment) (tail later : List circuit.Assignment)
    (run : circuit.ValidRun input output initial final (prior ++ (w :: tail) ++ later))
    (supported : ∀ row ∈ w :: tail, Supported row) :
    ∃ m f, Replay initial (prior.flatMap circuit.events) m ∧ Replay f (later.flatMap circuit.events) final ∧
      ∀ (s : SpecState), Preloaded initial s.state.tx_signers → Represents (circuit.stateIn w) m s →
        ∃ t, Steps (MatchingStep (traceEvents (w :: tail))) s (w :: tail) t ∧
          Represents (circuit.stateOut ((w :: tail).getLast (by simp))) f t ∧ Preloaded f t.state.tx_signers := by
  obtain ⟨m, f, before, segment, after⟩ := BoundaryReplay.slice prior w tail later run
  exact ⟨m, f, before, after, fun s preload rep =>
    traceRefinement s segment (SignerBridge.preloadPreserved before preload) rep supported⟩

private def witnessScope : EffectScope :=
  { parent := none, owner := .Coord 0, frame_id := 0, effects := Quint.Set.ofList [] }

private def witnessState : SpecState :=
  { last_event := .Start, state := { «starstream::new_tx» with
      tx_phase := .Running, effect_arena := [witnessScope], effect_head := some 0, effect_local_depth := 1 } }

private def witnessCarried : List F :=
  ((circuit.continuity.flatMap (·.links)).map Prod.snd).map fun c =>
    if c = CircuitRow.column "COL_TX_PHASE_BEFORE" then 1
    else if c = CircuitRow.column "COL_EFFECT_HEAD_BEFORE" then 1
    else if c = CircuitRow.column "COL_EFFECT_DEPTH_BEFORE" then 1
    else if c = CircuitRow.column "COL_EFFECT_ARENA_LEN_BEFORE" then 1
    else if c = CircuitRow.column "COL_METHOD_DICTIONARY_LEN_BEFORE" then 2
    else 0

/-- Two dictionary slots (all-zero and one), padded with zeros. -/
private def witnessMemory : MemoryState := fun memory address =>
  if memory = MethodMemory.table ∧ address = [8] then some 1 else some 0

private def witnessName (key : Int) : String :=
  EffectOperands.identity fun i => if key = 1 ∧ i = 0 then 1 else 0

private theorem witnessNode {i : Nat} {node : EffectScope}
    (lookup : witnessState.state.effect_arena[i]? = some node) : i = 0 ∧ node = witnessScope := by
  have bound := (List.getElem?_eq_some_iff.mp lookup).choose
  have first : i = 0 := by simp [witnessState] at bound; omega
  subst i
  exact ⟨rfl, (Option.some.inj lookup).symm⟩

/-- The entry relation is satisfiable on total memory. Every RAM cell is readable and zero,
and the method ROM is padded with zero entries beyond its two slots, as under Nightstream's
`Binding.Initial`. One scope is allocated and visible, with an empty set of registered effects. -/
theorem representsZeroInitialized : Represents witnessCarried witnessMemory witnessState where
  size := by decide
  txPhase := by decide
  curr := by decide
  currPhase := by decide
  stack := by decide
  head := by decide
  depth := by decide
  arenaLength := by decide
  parents := by
    intro i node lookup v cell
    obtain ⟨rfl, rfl⟩ := witnessNode lookup
    simp +decide [witnessMemory] at cell
    simp [← cell, witnessScope, headCode]
  links := by
    constructor
    · intro i visible
      have : i = 0 := (Option.some.inj visible).symm
      subst i; decide
    · intro node member i parent
      have : node = witnessScope := by simpa [witnessState] using member
      subst node; cases parent
  dispatch := by
    rw [show (registers witnessCarried).methods = 2 by decide]
    refine ⟨witnessName, ⟨?_, ?_⟩, ⟨?_, ?_⟩, ?_⟩
    · intro a b la ha lb hb same
      have apart : witnessName 0 ≠ witnessName 1 := by decide
      have ca : a = 0 ∨ a = 1 := by omega
      have cb : b = 0 ∨ b = 1 := by omega
      rcases ca with rfl | rfl <;> rcases cb with rfl | rfl
      · rfl
      · exact absurd same apart
      · exact absurd same.symm apart
      · rfl
    · intro key limbs lo hi cells
      apply EffectOperands.identity_congr
      intro i
      have cell := cells i
      have bound := i.isLt
      have ck : key = 0 ∨ key = 1 := by omega
      rcases ck with rfl | rfl <;> simp [witnessMemory] at cell ⊢ <;> split at cell <;> simp_all <;> omega
    · intro i node lookup
      obtain ⟨rfl, rfl⟩ := witnessNode lookup
      constructor <;> intro v cell <;> simp +decide [witnessMemory] at cell <;> subst v <;> decide
    · intro i slot v lo hi cell
      simp +decide [witnessMemory] at cell
      subst v
      simp only [registeredAt]
      constructor
      · intro h; cases h
      · rintro ⟨node, lookup, member⟩
        obtain ⟨rfl, rfl⟩ := witnessNode lookup
        simp [witnessScope] at member
    · intro pending
      exact absurd pending (by decide)
  localScopes := fun _ => .push (head := 0) witnessScope rfl (.base _ _)
  tokenDepth := by
    intro i token
    rw [show witnessState.state.curr = .Coord 0 from rfl] at token
    cases token

/-- info: 'TraceRefinement.representsZeroInitialized' depends on axioms: [propext, Classical.choice, Quot.sound] -/
#guard_msgs in
#print axioms representsZeroInitialized

/-- info: 'TraceRefinement.segmentRefinement' depends on axioms: [propext, Classical.choice, Quot.sound] -/
#guard_msgs in
#print axioms segmentRefinement

end TraceRefinement
