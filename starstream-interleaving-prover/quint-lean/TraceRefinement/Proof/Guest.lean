import TraceRefinement.Proof.Basic
import TraceRefinement.Circuit.EffectMemory
import TraceRefinement.Circuit.FrameMemory

/-! Signer checks, method queries, upcasts and scope mutations: the opcodes a guest runs outside a handler search. -/

open Veil StarstreamCircuit lean_bridge
open ProtogaLattice.Protocols.Memory.MemoryTrace (MemoryState Replay)
open CircuitRow (word)
open SignerROM (assertSignedBySelector requestedSigner)
open SignerBridge (Preloaded signerMember)
open PGLApplication (F)
open PopEffectHandlerFrame (popEffectHandlerFrameSelector effectDepthBefore effectDepthAfter)

namespace TraceRefinement.Proof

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

/-- HasMethod records the answer and leaves the abstract state unchanged. -/
private theorem hasMethodStep {events : EventSet} (s : SpecState) (resource : Int) (method : String)
    (present : Bool) (allowed : Allowed s .HasMethod)
    (bound : handleKey s resource ∈ s.state.resource_resolver)
    (utxo : «starstream::is_utxo» (Quint.Map.get s.state.resource_resolver (handleKey s resource)) = true)
    (answer : method ∈ Quint.Map.get s.state.enabled_methods
      (Quint.Map.get s.state.resource_resolver (handleKey s resource)) ↔ present = true)
    (available : (.HasMethodEvent { resource, method, present } : lean_bridge.Event) ∈ events) :
    BridgeStep events s .take_has_method { s with last_event := .HasMethodEvent { resource, method, present } } := by
  simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_has_method.ext.derived_eq,
    take_has_method.ext.tr]
  refine ⟨.HasMethodEvent { resource, method, present }, available, rfl, allowed, ?_, utxo, ?_, rfl⟩
  · simpa [handleKey, FieldRepresentation.get, getFrom] using bound
  · apply Bool.eq_iff_iff.mpr
    simpa [handleKey, FieldRepresentation.get, getFrom] using answer

private def afterPop (w : circuit.Assignment) (s : SpecState) (head : Int) : SpecState :=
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

private def quintOpcode : ExecutionRows.GuestOpcode → Opcode
  | .assertSignedBy => .AssertSignedBy
  | .hasMethod => .HasMethod
  | .upcast => .Upcast
  | .popEffectHandlerFrame => .PopEffectHandlerFrame
  | .pushEffectHandlerFrame => .PushEffectHandlerFrame
  | .addEffectHandler => .AddEffectHandler

private theorem guardOfBoundary {w op m s} (sel : ExecutionRows.GuestSelected op w)
    (satisfied : circuit.Sat w) (rep : Represents (registers (circuit.stateIn w)) m s) (wf : WellFormed s) :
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
  have turn : s.state.curr ≠ .Coord 0 := by
    have encoded := rep.curr
    rw [registersIn] at encoded
    exact runningOfCode encoded (ExecutionRows.rowCoroutinePositive sel satisfied (by cases op <;> decide))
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
    exact (ne_of_gt positive) (wf.token _ hc).1
  have addClass : op = .addEffectHandler → ∀ i, s.state.curr ≠ .Token i := by
    rintro rfl i hc
    have depth := rep.depth
    rw [registersIn] at depth
    have positive := (ExecutionRows.addScope sel satisfied).1
    change word w effectDepthBefore = _ at depth
    exact (ne_of_gt (depth ▸ positive : 0 < s.state.effect_local_depth)) (wf.token _ hc).1
  have pushClass : op = .pushEffectHandlerFrame → ∀ i, s.state.curr ≠ .Token i := by
    rintro rfl i hc
    have encoded := rep.curr
    rw [registersIn, hc] at encoded
    exact ExecutionRows.eventOwnerNotToken (Or.inl rfl) sel satisfied i encoded
  clear tx stack phase rep sel satisfied
  rcases live with h | h | h | h <;> cases hc : s.state.curr <;> cases op <;>
    simp_all [Allowed, quintOpcode, action_allowed, guest_executing, FieldRepresentation.get, getFrom]

/-- One accepted row constructs its abstract successor from its input boundary. -/
theorem advance {events : EventSet} {w op m f s} (sel : ExecutionRows.GuestSelected op w)
    (satisfied : circuit.Sat w) (replay : Replay m (circuit.events w) f)
    (rep : Represents (registers (circuit.stateIn w)) m s) (wf : WellFormed s) (available : RowAvailable events w)
    (membership : op = .assertSignedBy → requestedSigner w ∈ s.state.tx_signers) :
    ∃ t : SpecState, MatchingStep events w s t ∧
      Represents (registers (circuit.stateOut w)) f t ∧ t.state.tx_signers = s.state.tx_signers := by
  have allowed := guardOfBoundary sel satisfied rep wf
  obtain ⟨tx, curr, phase, stack, head, depth, arenaLength, parentMap, ctx, frames, _, nextCoord, nextUtxo, _, resources, counts, stamps, tokens, _, _, scan, ordinals⟩ := rep
  rw [registersIn] at tx curr phase stack head depth arenaLength ctx nextCoord nextUtxo resources stamps tokens
  replace ctx : DispatchContext (EffectDictionary.length w) m s := ctx
  have methods := EffectDictionary.lengthPreserved satisfied
  have running := ExecutionRows.running sel satisfied
  have ht := running.2.trans (running.1.symm.trans tx)
  have live : Resting s.state.curr_cid_phase := by
    have bound := ExecutionRows.guestPhase sel satisfied
    change word w (CircuitRow.column "COL_CURR_PHASE_BEFORE") = _ at phase
    rw [phase] at bound
    refine ⟨?_, ?_, ?_, ?_⟩ <;> intro pending <;> rw [pending] at bound <;> contradiction
  have guest := live.1
  have entering : Entered s.state.curr_cid_phase := by
    have bound := ExecutionRows.guestPhase sel satisfied
    change word w (CircuitRow.column "COL_CURR_PHASE_BEFORE") = _ at phase
    rw [phase] at bound
    constructor <;> intro pending <;> rw [pending] at bound <;> contradiction
  have coordStable := (ExecutionRows.nextCoordStable (by cases op <;> decide) sel satisfied).trans nextCoord
  have hn := (ExecutionRows.nextUtxoStable (by cases op <;> decide) sel satisfied).trans nextUtxo
  have hc : (rowRegisters w "_AFTER").curr = coroutineCode s.state.curr :=
    (ExecutionRows.currPreserved sel satisfied).trans curr
  have hp := (ExecutionRows.phasePreserved sel satisfied).trans phase
  have hs := (ExecutionRows.stackPreserved sel satisfied).trans stack
  have framesOut (other : op.rowOpcode.pushes = false) : CallFrames f s.state.call_stack :=
    frames.keep (FrameMemory.stable other sel satisfied replay)
  have idle {t : SpecState} (same : t.state.curr_cid_phase = s.state.curr_cid_phase)
      (waiting : t.state.curr_cid_phase = .EffectResumePending ∨ t.state.curr_cid_phase = .CallResultPending) : False :=
    waiting.elim (fun h => live.2.1 (same ▸ h)) (fun h => live.2.2.1 (same ▸ h))
  have readOnly (which : op = .assertSignedBy ∨ op = .hasMethod) (event : lean_bridge.Event) :
      Represents (registers (circuit.stateOut w)) f { s with last_event := event } := by
    rcases which with rfl | rfl <;> (
      obtain ⟨headEq, depthEq⟩ := ExecutionRows.guestScopeStable (by decide) sel satisfied
      have parents := BoundaryReplay.parentPreserved sel (by decide) replay
      have arena := (ExecutionRows.arenaStable (by decide) sel satisfied).trans arenaLength
      constructor <;> try first | rw [registersOut] | rw [parents]
      case abiMethods => exact ordinals.keep (by decide) sel satisfied replay rfl
      case output => exact outputStable (by decide) sel satisfied scan rfl rfl rfl
      case lastInput => exact lastInputRunning running.2
      exacts [ht, hc, hp, hs, headEq.trans head, depthEq.trans depth, arena, parentMap,
        .cast methods (contextKeepGuest (by decide) (by decide) sel replay ctx rfl guest),
        framesOut (by decide), fun h => (idle rfl h).elim, coordStable, hn, fun h => (entering.1 h).elim,
        resources.keep (by decide) sel satisfied replay rfl rfl rfl,
        counts.keep (by decide) sel satisfied replay rfl rfl,
        stamps.keep (by decide) sel satisfied replay rfl rfl,
        tokens.keep (by decide) sel satisfied replay rfl rfl rfl,
        fun h => (entering.2 h).elim])
  have path := wf.localScopes guest
  cases op with
  | upcast =>
    have parents := BoundaryReplay.parentPreserved sel (by decide) replay
    have arena := (ExecutionRows.arenaStable (by decide) sel satisfied).trans arenaLength
    obtain ⟨headEq, depthEq⟩ := ExecutionRows.guestScopeStable (by decide) sel satisfied
    obtain ⟨bound, fresh, out⟩ := resources.upcast sel satisfied replay curr
    refine ⟨afterUpcast s (word w ResourceRows.secondHandle) (word w ResourceRows.handle),
      matchingStepOfBranch .upcast sel.active rfl
        (upcastStep s _ _ allowed bound fresh (available _ sel.active)), ?_, rfl⟩
    constructor <;> try first | rw [registersOut] | rw [parents]
    case abiMethods => exact ordinals.keep (by decide) sel satisfied replay rfl
    case output => exact outputStable (by decide) sel satisfied scan rfl rfl rfl
    case lastInput => exact lastInputRunning running.2
    exacts [ht, hc, hp, hs, headEq.trans head, depthEq.trans depth, arena, parentMap,
      .cast methods (contextKeepGuest (by decide) (by decide) sel replay ctx rfl guest),
      framesOut (by decide), fun h => (idle rfl h).elim, coordStable, hn, fun h => (entering.1 h).elim,
      out, counts.keep (by decide) sel satisfied replay rfl rfl,
      stamps.keep (by decide) sel satisfied replay rfl rfl,
      tokens.keep (by decide) sel satisfied replay rfl rfl rfl,
      fun h => (entering.2 h).elim]
  | hasMethod =>
    obtain ⟨bound, target, answer⟩ := stamps.query (by decide) resources.resolver wf sel satisfied replay curr
    simp only [ExecutionRows.GuestOpcode.rowOpcode, reduceCtorEq, false_or] at answer
    refine ⟨{ s with last_event := rowEvent w .hasMethod },
      matchingStepOfBranch .hasMethod sel.active rfl
        (hasMethodStep s _ _ _ allowed bound (by rw [target]; rfl) answer (available _ sel.active)), readOnly (Or.inr rfl) _, rfl⟩
  | assertSignedBy =>
    refine ⟨{ s with last_event := .AssertSignedByEvent (requestedSigner w) },
      matchingStepOfBranch .assertSignedBy sel.active rfl
        (assertSignedByStep s allowed (membership rfl) (available _ sel.active)), readOnly (Or.inl rfl) _, rfl⟩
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
    constructor <;> try first | rw [registersOut] | rw [parents]
    case abiMethods => exact ordinals.keep (by decide) sel satisfied replay rfl
    case output => exact outputStable (by decide) sel satisfied scan rfl rfl rfl
    case lastInput => exact lastInputRunning running.2
    exacts [ht, hc, hp, hs, parent, rfl, arena, parentMap,
      .cast methods (contextKeepGuest (by decide) (by decide) sel replay ctx rfl guest),
      framesOut (by decide), fun h => (idle rfl h).elim, coordStable, hn, fun h => (entering.1 h).elim,
      resources.keep (by decide) sel satisfied replay rfl rfl rfl,
      counts.keep (by decide) sel satisfied replay rfl rfl,
      stamps.keep (by decide) sel satisfied replay rfl rfl,
      tokens.keep (by decide) sel satisfied replay rfl rfl rfl,
      fun h => (entering.2 h).elim]
  | pushEffectHandlerFrame =>
    let id := Operands.effectFrameId w
    have bound := ExecutionRows.frameBound satisfied
    have range : «starstream::is_u32» id = true := by
      simp [«starstream::is_u32», Quint.Int.pow, id, Operands.effectFrameId, word]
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
    refine ⟨afterPush s id, matchingStepOfBranch .pushEffectHandlerFrame sel.active rfl
        (pushStep s id allowed range (available _ sel.active)), ?_, rfl⟩
    constructor <;> try rw [registersOut]
    case abiMethods => exact ordinals.keep (by decide) sel satisfied replay rfl
    case output => exact outputStable (by decide) sel satisfied scan rfl rfl rfl
    case lastInput => exact lastInputRunning running.2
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
    · exact .cast methods (contextPush sel replay ctx guest alloc curr)
    · exact framesOut (by decide)
    · exact fun h => (idle rfl h).elim
    · exact coordStable
    · exact hn
    · exact fun h => (entering.1 h).elim
    · exact resources.keep (by decide) sel satisfied replay rfl rfl rfl
    · exact counts.keep (by decide) sel satisfied replay rfl rfl
    · exact stamps.keep (by decide) sel satisfied replay rfl rfl
    · exact tokens.keep (by decide) sel satisfied replay rfl rfl rfl
    · exact fun h => (entering.2 h).elim
  | addEffectHandler =>
    have facts := ExecutionRows.addScope sel satisfied
    have pos : 0 < s.state.effect_local_depth := depth ▸ facts.1
    obtain ⟨i, hi, valid⟩ := path.positive pos
    let effect := Operands.eventIdentity w
    have parents := BoundaryReplay.parentPreserved sel (by decide) replay
    have arena := (ExecutionRows.arenaStable (by decide) sel satisfied).trans arenaLength
    refine ⟨afterAdd s i effect, matchingStepOfBranch .addEffectHandler sel.active rfl
        (addStep s i effect allowed pos hi (available _ sel.active)), ?_, rfl⟩
    constructor <;> try first | rw [registersOut] | rw [parents]
    case abiMethods => exact ordinals.keep (by decide) sel satisfied replay rfl
    case output => exact outputStable (by decide) sel satisfied scan rfl rfl rfl
    case lastInput => exact lastInputRunning running.2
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
    · change word w (CircuitRow.column "COL_EFFECT_HEAD_BEFORE") = _ at head
      exact .cast methods (contextAdd sel satisfied replay ctx guest i valid (by simpa only [hi, headCode] using head))
    · exact framesOut (by decide)
    · exact fun h => (idle rfl h).elim
    · exact coordStable
    · exact hn
    · exact fun h => (entering.1 h).elim
    · exact resources.keep (by decide) sel satisfied replay rfl rfl rfl
    · exact counts.keep (by decide) sel satisfied replay rfl rfl
    · exact stamps.keep (by decide) sel satisfied replay rfl rfl
    · exact tokens.keep (by decide) sel satisfied replay rfl rfl rfl
    · exact fun h => (entering.2 h).elim

end TraceRefinement.Proof
