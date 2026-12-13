import TraceRefinement.Spec.CallStack

/-! What every state of the imported Quint module satisfies, whatever circuit it is compared
with: the transitions preserve it, and the initial state has it. -/

open Veil lean_bridge

namespace TraceRefinement

set_option maxRecDepth 8192

/-- The effect arena, the local scope path, token turns and the call stack are consistent. -/
structure WellFormed (s : SpecState) : Prop where
  links : ArenaLinks s.state.effect_arena s.state.effect_head
  localScopes : s.state.curr_cid_phase ≠ .EffectHandlerPending →
    LocalScopes s.state.effect_arena s.state.effect_head s.state.effect_local_depth
  token : TokenIdle s
  saved : SavedFrames s.state.effect_arena s.state.call_stack
  enabled : Enabled s
  instances : Instances s
  anchored : Anchored s

/-- A transaction that has not started has no scopes, no frames, and a coordinator's turn. -/
theorem WellFormed.initial {s : SpecState} (start : s.state = «starstream::new_tx») : WellFormed s := by
  refine ⟨⟨?_, ?_⟩, ?_, ?_, ?_, ⟨?_, ?_, ?_⟩, ⟨?_, ?_⟩, ⟨?_, ?_, ?_, ?_, ?_⟩⟩
  · rw [start]; intro i h; cases h
  · rw [start]; intro node member; cases member
  · rw [start]; exact fun _ => .base _ _
  · intro i h; rw [start] at h; cases h
  · rw [start]; intro frame member; cases member
  · rw [start]; intro i h; cases h
  · rw [start]; intro frame member; cases member
  · rw [start]; intro node member; cases member
  · rw [start]; exact Nat.zero_le _
  · rw [start]; intro h; cases h
  · rw [start]; exact List.isChain_nil
  · rw [start]; intro _ _ top member; cases member
  · rw [start]; intro _ top member; cases member
  · rw [start]; intro frame member; cases member
  · rw [start]; intro _ frame member; cases member

/-- What `action_allowed` grants an opcode that tokens cannot run. -/
private theorem guestAllowed {s : SpecState} {op : Opcode}
    (which : op = .PushEffectHandlerFrame ∨ op = .AddEffectHandler ∨ op = .PopEffectHandlerFrame)
    (allowed : Allowed s op) :
    (∀ i, s.state.curr ≠ .Token i) ∧ Resting s.state.curr_cid_phase := by
  rcases which with rfl | rfl | rfl <;> cases hc : s.state.curr <;> cases hp : s.state.curr_cid_phase <;>
    simp_all [Allowed, action_allowed, guest_executing, Resting, FieldRepresentation.get, getFrom]

private theorem raiseAllowed {s : SpecState} (allowed : Allowed s .RaiseEffect) :
    (∀ i, s.state.curr ≠ .Token i) ∧ Resting s.state.curr_cid_phase := by
  cases hc : s.state.curr <;> cases hp : s.state.curr_cid_phase <;>
    simp_all [Allowed, action_allowed, Resting, FieldRepresentation.get, getFrom]

private theorem searchAllowed {s : SpecState} {op : Opcode}
    (which : op = .SkipEffectHandler ∨ op = .EnterEffectHandler) (allowed : Allowed s op) :
    s.state.curr_cid_phase = .EffectHandlerPending := by
  rcases which with rfl | rfl <;> cases hc : s.state.curr <;> cases hp : s.state.curr_cid_phase <;>
    simp_all [Allowed, action_allowed, FieldRepresentation.get, getFrom]

private theorem exitAllowed {s : SpecState} (allowed : Allowed s .ExitEffectHandler) :
    (∀ i, s.state.curr ≠ .Token i) ∧ 0 < s.state.call_stack.length := by
  cases hc : s.state.curr <;> cases hp : s.state.curr_cid_phase <;>
    simp_all [Allowed, action_allowed, Quint.List.length, FieldRepresentation.get, getFrom]

private theorem receiverAllowed {s : SpecState} {op : Opcode} {phase : CurrPhase}
    (which : (op = .ResumeEffect ∧ phase = .EffectResumePending) ∨ (op = .ReceiveCallResult ∧ phase = .CallResultPending))
    (allowed : Allowed s op) :
    (∀ i, s.state.curr ≠ .Token i) ∧ 0 < s.state.call_stack.length ∧ s.state.curr_cid_phase = phase := by
  rcases which with ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ <;> cases hc : s.state.curr <;> cases hp : s.state.curr_cid_phase <;>
    simp_all [Allowed, action_allowed, Quint.List.length, FieldRepresentation.get, getFrom]

private theorem returnAllowed {s : SpecState} (allowed : Allowed s .Return) :
    0 < s.state.call_stack.length ∧ s.state.curr_cid_phase ≠ .EffectHandlerPending ∧
      ¬Returned s.state.curr_cid_phase := by
  cases hc : s.state.curr <;> cases hp : s.state.curr_cid_phase <;>
    simp_all [Allowed, action_allowed, Returned, Quint.List.length, FieldRepresentation.get, getFrom]

private theorem enterAllowed {s : SpecState} (allowed : Allowed s .EnterEffectHandler) :
    0 < s.state.call_stack.length := by
  cases hc : s.state.curr <;> cases hp : s.state.curr_cid_phase <;>
    simp_all [Allowed, action_allowed, Quint.List.length, FieldRepresentation.get, getFrom]

private theorem pendingRuns {phase : CurrPhase} (pending : phase = .EffectHandlerPending) : ¬Returned phase := by
  subst pending; intro r; rcases r with h | h | h <;> cases h

/-- An allocated head as a list index. -/
private theorem ArenaLinks.node {arena : List EffectScope} {i : Int} (links : ArenaLinks arena (some i)) :
    ∃ j : Nat, i = j ∧ arena[j]? = some (Quint.List.nth arena i) := by
  obtain ⟨lo, hi⟩ := links.visible i rfl
  refine ⟨i.toNat, by omega, ?_⟩
  have lt : i.toNat < arena.length := by omega
  simp [Quint.List.nth, List.getD_eq_getElem?_getD, lt, show ¬i < 0 by omega]

theorem WellFormed.push {s : SpecState} (wf : WellFormed s) (id : Int) (allowed : Allowed s .PushEffectHandlerFrame) :
    WellFormed (afterPush s id) := by
  obtain ⟨nonToken, resting⟩ := guestAllowed (Or.inl rfl) allowed
  exact ⟨wf.links.allocate id, fun _ => (wf.localScopes resting.1).allocate id,
    fun i hi => (nonToken i hi).elim, wf.saved.allocate id,
    .move rfl wf.enabled.curr wf.enabled.callers fun node member => by
      rcases List.mem_append.mp member with old | new
      · exact wf.enabled.owners node old
      · rw [List.mem_singleton.mp new]; exact wf.enabled.curr,
    ⟨wf.instances.count, wf.instances.receiver⟩,
    wf.anchored.linked.transport (pushKeeps s id),
    fun _ _ top member kind => (wf.anchored.running resting.1 resting.running top member kind).allocate id,
    fun r => (resting.running r).elim, wf.anchored.below, wf.anchored.top⟩

theorem WellFormed.pop {s : SpecState} (wf : WellFormed s) (i : Int) (allowed : Allowed s .PopEffectHandlerFrame)
    (positive : 0 < s.state.effect_local_depth) (head : s.state.effect_head = some i) :
    WellFormed (afterPopScope s i) := by
  obtain ⟨nonToken, resting⟩ := guestAllowed (Or.inr (Or.inr rfl)) allowed
  have path := wf.localScopes resting.1
  rw [head] at path
  obtain ⟨j, rfl, lookup⟩ := (head ▸ wf.links).node
  exact ⟨wf.links.parent lookup, fun _ => path.pop positive, fun k hk => (nonToken k hk).elim, wf.saved,
    ⟨wf.enabled.curr, wf.enabled.callers, wf.enabled.owners⟩,
    ⟨wf.instances.count, wf.instances.receiver⟩, wf.anchored.linked,
    fun _ _ top member kind => Above.pop (head ▸ wf.anchored.running resting.1 resting.running top member kind) positive,
    fun r => (resting.running r).elim, wf.anchored.below, wf.anchored.top⟩

theorem WellFormed.add {s : SpecState} (wf : WellFormed s) (i : Int) (effect : String)
    (allowed : Allowed s .AddEffectHandler) (head : s.state.effect_head = some i) :
    WellFormed (afterAdd s i effect) := by
  obtain ⟨nonToken, resting⟩ := guestAllowed (Or.inr (Or.inl rfl)) allowed
  obtain ⟨j, rfl, -⟩ := (head ▸ wf.links).node
  exact ⟨wf.links.register j effect, fun _ => (wf.localScopes resting.1).register j effect,
    fun k hk => (nonToken k hk).elim, wf.saved.register j effect,
    .move rfl wf.enabled.curr wf.enabled.callers fun node member => by
      obtain ⟨old, present, owner⟩ := addOwner s j effect node member
      rw [owner]; exact wf.enabled.owners old present,
    ⟨wf.instances.count, wf.instances.receiver⟩,
    wf.anchored.linked.transport (addKeeps s j effect),
    fun _ _ top member kind => (wf.anchored.running resting.1 resting.running top member kind).transport (addKeeps s j effect),
    fun r => (resting.running r).elim, wf.anchored.below, wf.anchored.top⟩

theorem WellFormed.raise {s : SpecState} (wf : WellFormed s) (effect : String) (args : List Int)
    (allowed : Allowed s .RaiseEffect) : WellFormed (afterRaise s effect args) := by
  obtain ⟨nonToken, resting⟩ := raiseAllowed allowed
  refine ⟨wf.links, fun h => (h rfl).elim, fun i hi => (nonToken i hi).elim,
    wf.saved.raise _ resting ⟨fun h => (by cases h), fun i hi => (nonToken i hi).elim, wf.links.visible,
      wf.localScopes resting.1⟩,
    .move rfl wf.enabled.curr (fun frame member => by
      rcases List.mem_append.mp member with old | new
      · exact wf.enabled.callers frame old
      · rw [List.mem_singleton.mp new]; exact wf.enabled.curr) wf.enabled.owners,
    ⟨(calls_snoc _ _).trans_le wf.instances.count, fun h => (by cases h)⟩,
    wf.anchored.linked.push _ (wf.anchored.running resting.1 resting.running),
    fun h => (h rfl).elim, fun r => (pendingRuns rfl r).elim, ?_, ?_⟩
  · intro frame member
    rw [show (afterRaise s effect args).state.call_stack.dropLast = s.state.call_stack from List.dropLast_concat] at member
    exact wf.anchored.units resting.running frame member
  · intro _ frame member
    rw [show (afterRaise s effect args).state.call_stack.getLast? = some _ from List.getLast?_concat] at member
    obtain rfl := Option.some.inj (Option.mem_def.mp member)
    rfl

theorem WellFormed.skip {s : SpecState} (wf : WellFormed s) (i : Int) (allowed : Allowed s .SkipEffectHandler)
    (head : s.state.effect_head = some i) : WellFormed (afterSkip s i) := by
  have pending := searchAllowed (Or.inl rfl) allowed
  obtain ⟨j, rfl, lookup⟩ := (head ▸ wf.links).node
  exact ⟨wf.links.parent lookup, fun h => (h pending).elim, wf.token, wf.saved,
    ⟨wf.enabled.curr, wf.enabled.callers, wf.enabled.owners⟩, ⟨wf.instances.count, wf.instances.receiver⟩,
    wf.anchored.linked, fun h => (h pending).elim, fun r => (pendingRuns pending r).elim,
    wf.anchored.below, wf.anchored.top⟩

theorem WellFormed.enter {s : SpecState} (wf : WellFormed s) (i id : Int) (effect : String) (args : List Int)
    (allowed : Allowed s .EnterEffectHandler) (kind : («utils::last» s.state.call_stack).kind = .EffectCall)
    (head : s.state.effect_head = some i) : WellFormed (afterEnter s i id effect args) := by
  have pending := searchAllowed (Or.inr rfl) allowed
  have nonempty := enterAllowed allowed
  obtain ⟨j, rfl, lookup⟩ := (head ▸ wf.links).node
  refine ⟨wf.links.parent lookup, fun _ => .base _ _, fun _ _ => ⟨rfl, fun h => by cases h⟩, wf.saved,
    .move rfl (wf.enabled.owners _ (List.mem_of_getElem? lookup)) wf.enabled.callers wf.enabled.owners,
    ⟨wf.instances.count, fun h => (by cases h)⟩,
    wf.anchored.linked, ?_, fun r => (by rcases r with h | h | h <;> cases h),
    wf.anchored.below, fun _ => wf.anchored.top (pendingRuns pending)⟩
  intro _ _ top member other
  obtain rfl := Option.some.inj ((lastOption nonempty).symm.trans (Option.mem_def.mp member))
  exact absurd kind other

theorem WellFormed.exit {s : SpecState} (wf : WellFormed s) (result : List Int)
    (allowed : Allowed s .ExitEffectHandler) : WellFormed (afterExit s result) := by
  obtain ⟨nonToken, nonempty⟩ := exitAllowed allowed
  have context := wf.saved.top nonempty
  refine ⟨⟨context.head, wf.links.stored⟩, fun _ => context.scopes, fun i hi => (nonToken i hi).elim, ?_,
    .move rfl wf.enabled.curr (stackAfterExit s result ▸ wf.enabled.result result) wf.enabled.owners,
    wf.instances.result nonempty result (stackAfterExit s result) rfl (fun h => (by cases h)),
    wf.anchored.finish nonempty result rfl (stackAfterExit s result) rfl rfl (Or.inl rfl)⟩
  rw [stackAfterExit]
  exact wf.saved.result _

theorem WellFormed.resume {s : SpecState} (wf : WellFormed s) (result : List Int)
    (allowed : Allowed s .ResumeEffect) (kind : («utils::last» s.state.call_stack).kind = .EffectCall) :
    WellFormed (afterResume s result) := by
  obtain ⟨-, nonempty, pending⟩ := receiverAllowed (Or.inl ⟨rfl, rfl⟩) allowed
  have context := wf.saved.top nonempty
  have resting := wf.saved.resting nonempty
  obtain ⟨head, depth⟩ := wf.anchored.returned (pending ▸ Or.inl rfl) _ (lastOption nonempty)
  refine ⟨wf.links, fun _ => wf.localScopes (by rw [pending]; decide),
    fun i hi => ⟨depth.trans (context.idle i hi), resting.2.1⟩, ?_,
    .move rfl (wf.enabled.callers _ (lastFrame_mem nonempty)) (stackAfterResume s result ▸ wf.enabled.pop _)
      wf.enabled.owners,
    .pop nonempty (stackAfterResume s result) (by rw [if_pos kind]; exact wf.instances.count) resting.2.2.1,
    wf.anchored.pop nonempty rfl (stackAfterResume s result) head depth resting.running⟩
  rw [stackAfterResume]
  exact wf.saved.pop _

theorem WellFormed.receive {s : SpecState} (wf : WellFormed s) (result : List Int)
    (allowed : Allowed s .ReceiveCallResult) (caller : («utils::last» s.state.call_stack).caller = s.state.curr) :
    WellFormed (afterReceive s result) := by
  obtain ⟨nonToken, nonempty, pending⟩ := receiverAllowed (Or.inr ⟨rfl, rfl⟩) allowed
  obtain ⟨head, depth⟩ := wf.anchored.returned (pending ▸ Or.inr (Or.inl rfl)) _ (lastOption nonempty)
  refine ⟨wf.links, fun _ => wf.localScopes (by rw [pending]; decide),
    fun i hi => (nonToken i (caller.symm.trans hi)).elim, ?_,
    .move rfl (wf.enabled.callers _ (lastFrame_mem nonempty)) (stackAfterReceive s result ▸ wf.enabled.pop _)
      wf.enabled.owners,
    .pop nonempty (stackAfterReceive s result) (by
      have call := wf.instances.receiver pending _ (lastOption nonempty)
      have below := callsBelow nonempty
      have count := wf.instances.count
      rw [if_neg call] at below ⊢
      rw [instancesAfterReceive]
      omega) (wf.saved.resting nonempty).2.2.1,
    wf.anchored.pop nonempty rfl (stackAfterReceive s result) head depth (wf.saved.resting nonempty).running⟩
  rw [stackAfterReceive]
  exact wf.saved.pop _

/-- A return hands the turn back with the local depth the frame saved. The head needs no
restoring: with no scope of its own left open, the callee sees the head it was called with. -/
theorem WellFormed.return {s : SpecState} (wf : WellFormed s) (result : List Int) (allowed : Allowed s .Return)
    (kind : («utils::last» s.state.call_stack).kind = .ProgramCall ∨
      («utils::last» s.state.call_stack).kind = .ConstructorCall)
    (balanced : s.state.effect_local_depth = 0) : WellFormed (afterReturn s result) := by
  obtain ⟨nonempty, searching, running⟩ := returnAllowed allowed
  have context := wf.saved.top nonempty
  have head : s.state.effect_head = («utils::last» s.state.call_stack).saved_effect_head :=
    (wf.anchored.running searching running _ (lastOption nonempty)
      (by rcases kind with h | h <;> rw [h] <;> decide)).grounded balanced
  have phase : (afterReturn s result).state.curr_cid_phase ≠ .EffectResumePending := by
    simp only [afterReturn]; split_ifs <;> decide
  have call : («utils::last» s.state.call_stack).kind ≠ .EffectCall := by
    rcases kind with h | h <;> rw [h] <;> decide
  refine ⟨wf.links, fun _ => head ▸ context.scopes, fun i hi => ⟨context.idle i hi, phase⟩, ?_, ?_, ?_, ?_⟩
  · by_cases root : («utils::last» s.state.call_stack).caller = .Coord 0
    · rw [stackAfterRootReturn s result root]; exact wf.saved.pop _
    · rw [stackAfterReturn s result root]; exact wf.saved.result _
  · refine .move rfl (wf.enabled.callers _ (lastFrame_mem nonempty)) ?_ wf.enabled.owners
    by_cases root : («utils::last» s.state.call_stack).caller = .Coord 0
    · rw [stackAfterRootReturn s result root]; exact wf.enabled.pop _
    · rw [stackAfterReturn s result root]; exact wf.enabled.result result
  · by_cases root : («utils::last» s.state.call_stack).caller = .Coord 0
    · exact .pop nonempty (stackAfterRootReturn s result root) (wf.instances.count.trans (Nat.le_add_right _ _))
        (by simp only [afterReturn, root, ↓reduceIte]; decide)
    · exact wf.instances.result nonempty result (stackAfterReturn s result root) rfl fun _ => call
  · by_cases root : («utils::last» s.state.call_stack).caller = .Coord 0
    · exact wf.anchored.pop nonempty rfl (stackAfterRootReturn s result root) head rfl
        (by simp only [afterReturn, root, ↓reduceIte]; intro r; rcases r with h | h | h <;> cases h)
    · exact wf.anchored.finish nonempty result rfl (stackAfterReturn s result root) head rfl
        (by simp only [afterReturn, root, ↓reduceIte]; split_ifs <;> simp [Returned])

local macro "fields" : tactic =>
  `(tactic| dsimp +instances only [FieldRepresentation.get, FieldRepresentation.setSingle, getFrom,
    setIn, id, CanonicalField.set, IteratedArrow.curry, IteratedArrow.uncurry,
    FieldUpdatePat.match, IteratedProd.patCmp, Option.elim, ↓reduceIte])

local macro "fields" "at" h:ident : tactic =>
  `(tactic| dsimp +instances only [FieldRepresentation.get, FieldRepresentation.setSingle, getFrom,
    setIn, id, CanonicalField.set, IteratedArrow.curry, IteratedArrow.uncurry,
    FieldUpdatePat.match, IteratedProd.patCmp, Option.elim, ↓reduceIte] at $h:ident)

/-- Every transition of the imported module preserves well-formedness. -/
theorem WellFormed.step {events : EventSet} {s t : SpecState} {branch : Label events}
    (wf : WellFormed s) (h : BridgeStep events s branch t) : WellFormed t := by
  cases branch
  case take =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take.ext.derived_eq, take.ext.tr] at h
    exact absurd trivial h
  case take_assert_signed_by =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_assert_signed_by.ext.derived_eq, take_assert_signed_by.ext.tr] at h
    obtain ⟨x, -, kind, -, -, rfl⟩ := h
    exact ⟨wf.links, wf.localScopes, wf.token, wf.saved, ⟨wf.enabled.curr, wf.enabled.callers, wf.enabled.owners⟩,
      ⟨wf.instances.count, wf.instances.receiver⟩, wf.anchored.linked, wf.anchored.running,
      wf.anchored.returned, wf.anchored.below, wf.anchored.top⟩
  case take_push_effect_handler_frame =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_push_effect_handler_frame.ext.derived_eq, take_push_effect_handler_frame.ext.tr] at h
    obtain ⟨x, -, kind, allowed, -, rfl⟩ := h
    cases x <;> try contradiction
    exact wf.push _ allowed
  case take_pop_effect_handler_frame_2 =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_pop_effect_handler_frame_2.ext.derived_eq, take_pop_effect_handler_frame_2.ext.tr] at h
    obtain ⟨x, -, kind, allowed, positive, present, next⟩ := h
    cases x <;> try contradiction
    fields at present; fields at next
    cases head : s.state.effect_head with
    | none => rw [head] at present; cases present
    | some i =>
      rw [head] at next
      subst next
      exact wf.pop i allowed positive head
  case take_pop_effect_handler_frame_3 =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_pop_effect_handler_frame_3.ext.derived_eq, take_pop_effect_handler_frame_3.ext.tr] at h
    exact absurd trivial h
  case take_add_effect_handler_5 =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_add_effect_handler_5.ext.derived_eq, take_add_effect_handler_5.ext.tr] at h
    obtain ⟨x, -, kind, allowed, -, present, next⟩ := h
    cases x <;> try contradiction
    fields at present; fields at next
    cases head : s.state.effect_head with
    | none => rw [head] at present; cases present
    | some i =>
      rw [head] at next
      subst next
      rename_i effect
      refine cast (congrArg WellFormed ?_) (wf.add i effect allowed head)
      simp only [afterAdd, head, eq_self, ite_true]
  case take_add_effect_handler_6 =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_add_effect_handler_6.ext.derived_eq, take_add_effect_handler_6.ext.tr] at h
    exact absurd trivial h
  case take_raise_effect =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_raise_effect.ext.derived_eq, take_raise_effect.ext.tr] at h
    obtain ⟨x, -, kind, allowed, -, rfl⟩ := h
    cases x <;> try contradiction
    exact wf.raise _ _ allowed
  case take_skip_effect_handler_8 =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_skip_effect_handler_8.ext.derived_eq, take_skip_effect_handler_8.ext.tr] at h
    obtain ⟨x, -, kind, allowed, -, -, present, -, next⟩ := h
    cases x <;> try contradiction
    fields at present; fields at next
    cases head : s.state.effect_head with
    | none => rw [head] at present; cases present
    | some i =>
      rw [head] at next
      subst next
      exact wf.skip i allowed head
  case take_skip_effect_handler_9 =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_skip_effect_handler_9.ext.derived_eq, take_skip_effect_handler_9.ext.tr] at h
    exact absurd trivial h
  case take_skip_effect_handler_10 =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_skip_effect_handler_10.ext.derived_eq, take_skip_effect_handler_10.ext.tr] at h
    exact absurd trivial h
  case take_enter_effect_handler_11 =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_enter_effect_handler_11.ext.derived_eq, take_enter_effect_handler_11.ext.tr] at h
    obtain ⟨x, -, kind, allowed, -, effect, -, -, present, -, -, next⟩ := h
    cases x <;> try contradiction
    fields at present; fields at next
    cases head : s.state.effect_head with
    | none => rw [head] at present; cases present
    | some i =>
      rw [head] at next
      subst next
      exact wf.enter i _ _ _ allowed effect head
  case take_enter_effect_handler_12 =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_enter_effect_handler_12.ext.derived_eq, take_enter_effect_handler_12.ext.tr] at h
    exact absurd trivial h
  case take_exit_effect_handler =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_exit_effect_handler.ext.derived_eq, take_exit_effect_handler.ext.tr] at h
    obtain ⟨x, -, kind, allowed, -, -, -, rfl⟩ := h
    cases x <;> try contradiction
    exact wf.exit _ allowed
  case take_resume_effect =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_resume_effect.ext.derived_eq, take_resume_effect.ext.tr] at h
    obtain ⟨x, -, kind, allowed, -, effect, -, rfl⟩ := h
    cases x <;> try contradiction
    exact wf.resume _ allowed effect
  case take_receive_call_result =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_receive_call_result.ext.derived_eq, take_receive_call_result.ext.tr] at h
    obtain ⟨x, -, kind, allowed, -, caller, -, rfl⟩ := h
    cases x <;> try contradiction
    exact wf.receive _ allowed caller
  case take_return_ =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_return_.ext.derived_eq, take_return_.ext.tr] at h
    obtain ⟨x, -, kind, allowed, -, frame, balanced, -, next⟩ := h
    cases x <;> try contradiction
    rename_i result
    refine cast (congrArg WellFormed ?_) (wf.return result allowed frame balanced)
    rw [← next]
    fields
    unfold afterReturn
    by_cases root : («utils::last» s.state.call_stack).caller = .Coord 0 <;> simp [root]

end TraceRefinement
