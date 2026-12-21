import TraceRefinement.Spec.Abi
import TraceRefinement.Spec.Invocations
import TraceRefinement.Spec.Output

/-! What every state of the imported Quint module satisfies, whatever circuit it is compared
with: the transitions preserve it, and the initial state has it. -/

open Veil lean_bridge

namespace TraceRefinement

set_option maxRecDepth 8192

/-- Only coordinator entry can have outstanding resource arguments. -/
def PendingResources (s : SpecState) : Prop :=
  s.state.pending_resources = «starstream::empty_pending_resources» ∨
    (s.state.curr_cid_phase = .CallEnterPending ∧ ∃ i, s.state.curr = .Coord i)

theorem PendingResources.empty {s : SpecState} (h : PendingResources s)
    (past : s.state.curr_cid_phase ≠ .CallEnterPending) :
    s.state.pending_resources = «starstream::empty_pending_resources» :=
  h.resolve_right fun p => past p.1

/-- Inductive invariant over the imported Quint specification.

`WellFormed` tracks structural properties of the effect arena, call stack, instance stack
and output scan. The simulation proofs combine its map membership and list bounds with
`Represents`, action guards and circuit constraints to show that partial Quint operations
are defined on simulated steps. -/
structure WellFormed (s : SpecState) : Prop where
  loading : s.state.tx_phase = .Loading → s.state.curr_cid_phase = .Executing ∧
    Quint.List.length s.state.tx_inputs = s.state.next_utxo_id ∧ s.state.effect_local_depth = 0
  links : ArenaLinks s.state.effect_arena s.state.effect_head
  localScopes : s.state.curr_cid_phase ≠ .EffectHandlerPending →
    LocalScopes s.state.effect_arena s.state.effect_head s.state.effect_local_depth
  token : TokenIdle s
  saved : SavedFrames s.state.effect_arena s.state.call_stack
  enabled : Enabled s
  instances : Instances s
  context : ContextIdle s
  targets : AbiInitialized s
  lifecycle : MethodLifecycle s
  invocations : Invocations s
  pending : PendingResources s
  attachment : PendingAttachment s
  types : ResourceTypes s
  abi : AbiState s
  output : OutputInvariant s
  anchored : Anchored s

/-- Every allocated UTXO has an enabled-method set, even when it is empty. -/
theorem WellFormed.allocatedUtxo {s} (wf : WellFormed s) (i : Int) (lo : 0 ≤ i)
    (hi : i < s.state.next_utxo_id) : CoroutineId.Utxo i ∈ s.state.enabled_methods :=
  (wf.output i lo hi).1

/-- Execution-only replay starts empty. Transaction replay preloads only token owners and signers. -/
def Fresh (s : SpecState) : Prop :=
  s.last_event = .Start ∧
    (s.state = «starstream::new_tx» ∨
      ∃ owners signers, s.state = «starstream::new_transaction» owners signers)

theorem WellFormed.initial {s : SpecState} (fresh : Fresh s) : WellFormed s := by
  have start : ∃ count owners signers, s.state =
      { «starstream::new_tx» with preloaded_tokens := count, token_owners := owners, tx_signers := signers } := by
    rcases fresh.2 with start | ⟨owners, signers, start⟩
    · exact ⟨0, «starstream::new_tx».token_owners, Quint.Set.ofList [], start⟩
    · exact ⟨_, («starstream::new_transaction» owners signers).token_owners, signers, start⟩
  obtain ⟨count, owners, signers, start⟩ := start
  refine ⟨?_, ⟨?_, ?_⟩, ?_, ?_, ?_, ⟨?_, ?_, ?_⟩, ⟨?_, ?_⟩, ⟨?_, ?_, ?_, ?_⟩, ?_, ?_, ?_, ?_, ?_, ?_, ?_, ?_, ⟨?_, ?_, ?_, ?_, ?_⟩⟩
  · rw [start]; exact fun _ => ⟨rfl, rfl, rfl⟩
  · rw [start]; intro i h; cases h
  · rw [start]; intro node member; cases member
  · rw [start]; exact fun _ => .base _ _
  · intro i h; rw [start] at h; cases h
  · rw [start]; intro frame member; cases member
  · rw [start]; intro i h; cases h
  · rw [start]; intro frame member; cases member
  · rw [start]; intro node member; cases member
  · rw [start]; rfl
  · rw [start]; intro _ top member; cases member
  · rw [start]; exact Int.le_refl 1
  · rw [start]; intro member; cases member
  · rw [start]; intro _ mem; cases mem
  · rw [start]; exact fun _ => ⟨fun h => (nomatch h), fun h => (nomatch h), fun h => nomatch h⟩
  · unfold AbiInitialized; rw [start]; intro _ member; cases member
  · unfold MethodLifecycle; rw [start]; intro _ member; cases member
  · constructor <;> rw [start]
    · exact fun _ _ _ h => nomatch h
    · trivial
    · intro _ mem; cases mem
    · intro _ _ mem; cases mem
    · exact fun _ => Nat.zero_le 1
  · left; rw [start]; rfl
  · unfold PendingAttachment; rw [start]; exact fun h => nomatch h
  · constructor
    · rw [start]; intro i lo hi; exact absurd hi (Int.not_lt.mpr lo)
    · rw [start]; intro _ member; cases member
    · rw [start]; intro c mem; simp [«starstream::new_tx», «starstream::empty_pending_resources»] at mem
    · rw [start]; intro _ mem; cases mem
  · constructor
    · unfold AbiLengths; rw [start]; intro _ mem; cases mem
    · rw [start]; exact Int.le_refl 0
    · rw [start]; intro pos; exact absurd pos (Int.lt_irrefl 0)
  · unfold OutputInvariant; rw [start]; intro _ lo hi; exact absurd hi (Int.not_lt.mpr lo)
  · rw [start]; exact List.isChain_nil
  · rw [start]; intro _ _ top member; cases member
  · rw [start]; intro _ top member; cases member
  · rw [start]; intro frame member; cases member
  · rw [start]; intro _ frame member; cases member

/-- Only a running transaction takes an opcode. -/
private theorem runningAllowed {s : SpecState} {op : Opcode} (allowed : Allowed s op) : s.state.tx_phase = .Running := by
  simp_all [Allowed, action_allowed, FieldRepresentation.get, getFrom]

private theorem notRoot {s : SpecState} {op : Opcode} (allowed : Allowed s op) : s.state.curr ≠ .Coord 0 := by
  simp_all [Allowed, action_allowed, FieldRepresentation.get, getFrom]

/-- So an opcode never runs while the transaction is loading, which is what the `loading` part of
`WellFormed` asks about. -/
private theorem started {s : SpecState} {op : Opcode} (allowed : Allowed s op) : s.state.tx_phase ≠ .Loading := by
  rw [runningAllowed allowed]; exact fun h => nomatch h

/-- Only constructor entry can run while the newly allocated token lacks a type. -/
private theorem pastCtor {s : SpecState} {op : Opcode} (other : op ≠ .EnterConstructor)
    (allowed : Allowed s op) : s.state.curr_cid_phase ≠ .CtorEnterPending := by
  intro phase
  cases op <;> simp_all [Allowed, action_allowed, guest_executing, FieldRepresentation.get, getFrom]

theorem PendingResources.clear {s : SpecState} {op : Opcode} (h : PendingResources s)
    (allowed : Allowed s op) (other : op ≠ .EnterCall) :
    s.state.pending_resources = «starstream::empty_pending_resources» := by
  apply h.empty
  intro phase
  cases op <;> simp_all [Allowed, action_allowed, guest_executing, FieldRepresentation.get, getFrom]

/-- Control transfers leave token types, resource arguments and instances in place. -/
private theorem ResourceTypes.control {s t : SpecState} {op : Opcode} (h : ResourceTypes s)
    (allowed : Allowed s op) (other : op ≠ .EnterConstructor)
    (tokens : t.state.next_token_id = s.state.next_token_id) (types : t.state.token_type_ids = s.state.token_type_ids)
    (resolver : t.state.resource_resolver = s.state.resource_resolver)
    (args : t.state.pending_resources = s.state.pending_resources)
    (stack : t.state.instance_stack = s.state.instance_stack)
    (methods : t.state.enabled_methods = s.state.enabled_methods) : ResourceTypes t :=
  h.move (Or.inl (pastCtor other allowed)) tokens types
    (resolver ▸ h.bindings) (args ▸ h.arguments) stack (fun _ m => methods ▸ m)

/-- The opcodes that start or enter a call, or register methods, run in a resting phase. -/
private theorem restingAllowed {s : SpecState} {op : Opcode}
    (which : op = .NewUtxo ∨ op = .CallCoordinator ∨ op = .CallMethod ∨ op = .EnterConstructor ∨ op = .EnterCall ∨
      op = .YieldBegin ∨ op = .RegisterMethod)
    (allowed : Allowed s op) : Resting s.state.curr_cid_phase := by
  rcases which with rfl | rfl | rfl | rfl | rfl | rfl | rfl <;> cases hc : s.state.curr <;>
    cases hp : s.state.curr_cid_phase <;>
    simp_all [Allowed, action_allowed, Resting, FieldRepresentation.get, getFrom]

/-- An opcode that pushes a frame runs in a coroutine that has entered its body. -/
private theorem enteredAllowed {s : SpecState} {op : Opcode}
    (which : op = .NewUtxo ∨ op = .CallCoordinator ∨ op = .CallMethod ∨ op = .RaiseEffect)
    (allowed : Allowed s op) : Entered s.state.curr_cid_phase := by
  rcases which with rfl | rfl | rfl | rfl <;> cases hc : s.state.curr <;>
    cases hp : s.state.curr_cid_phase <;>
    simp_all [Allowed, action_allowed, Entered, FieldRepresentation.get, getFrom]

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
    (which : (op = .ResumeEffect ∧ phase = .EffectResumePending) ∨ (op = .ReceiveCallResult ∧ phase = .CallResultPending) ∨
      (op = .ReceiveNewResourceHandle ∧ phase = .NewResourceHandlePending))
    (allowed : Allowed s op) :
    (∀ i, s.state.curr ≠ .Token i) ∧ 0 < s.state.call_stack.length ∧ s.state.curr_cid_phase = phase := by
  rcases which with ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ <;> cases hc : s.state.curr <;>
    cases hp : s.state.curr_cid_phase <;>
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

/-- A step can change resting phases and extend the method and owner tables while
preserving the stacks, turn and effect context. -/
theorem WellFormed.keep {s t : SpecState} (wf : WellFormed s)
    (arena : t.state.effect_arena = s.state.effect_arena) (head : t.state.effect_head = s.state.effect_head)
    (depth : t.state.effect_local_depth = s.state.effect_local_depth) (curr : t.state.curr = s.state.curr)
    (stack : t.state.call_stack = s.state.call_stack)
    (instances : t.state.instance_stack = s.state.instance_stack)
    (methods : ∀ c, c ∈ s.state.enabled_methods → c ∈ t.state.enabled_methods)
    (allocator : t.state.next_coordinator_id = s.state.next_coordinator_id)
    (targets : AbiInitialized t) (lifecycle : MethodLifecycle t)
    (invocations : Invocations t) (pending : PendingResources t) (attachment : PendingAttachment t) (types : ResourceTypes t)
    (abi : AbiState t)
    (output : OutputInvariant t)
    (phase : t.state.curr_cid_phase = s.state.curr_cid_phase ∨
      (Resting s.state.curr_cid_phase ∧ Resting t.state.curr_cid_phase ∧ s.state.curr ≠ .Coord 0))
    (loading : t.state.tx_phase = .Loading →
      s.state.tx_phase = .Loading ∧ t.state.curr_cid_phase = s.state.curr_cid_phase ∧
      Quint.List.length t.state.tx_inputs = t.state.next_utxo_id) : WellFormed t := by
  have searching : t.state.curr_cid_phase ≠ .EffectHandlerPending → s.state.curr_cid_phase ≠ .EffectHandlerPending := by
    rcases phase with same | ⟨before, _⟩
    · rw [same]; exact id
    · exact fun _ => before.1
  have returned : Returned t.state.curr_cid_phase →
      Returned s.state.curr_cid_phase ∧ t.state.curr_cid_phase = s.state.curr_cid_phase := by
    rcases phase with same | ⟨_, after, _⟩
    · exact fun r => ⟨same ▸ r, same⟩
    · exact fun r => (after.running r).elim
  have unreturned : ¬Returned t.state.curr_cid_phase → ¬Returned s.state.curr_cid_phase := by
    rcases phase with same | ⟨before, _⟩
    · rw [same]; exact id
    · exact fun _ => before.running
  refine ⟨fun l => ⟨(loading l).2.1.trans (wf.loading (loading l).1).1, (loading l).2.2,
    depth.trans (wf.loading (loading l).1).2.2⟩, by rw [arena, head]; exact wf.links,
    fun search => by rw [arena, head, depth]; exact wf.localScopes (searching search), ?_,
    by rw [arena, stack]; exact wf.saved, ?_, ?_,
    wf.context.same allocator instances arena (by
      intro eq
      have root := curr.symm.trans eq
      rw [phase.resolve_right (fun moved => moved.2.2 root)]
      exact wf.context.root root),
    targets, lifecycle, invocations, pending, attachment, types, abi, output, ?_⟩
  · intro i turn
    rw [curr] at turn
    rw [depth]
    exact ⟨(wf.token i turn).1, fun resume => (wf.token i turn).2 ((returned (Or.inl resume)).2 ▸ resume)⟩
  · exact ⟨fun i turn => by rw [curr]; exact methods _ (wf.enabled.curr i (curr.symm.trans turn)),
      fun frame member i caller => methods _ (wf.enabled.callers frame (stack ▸ member) i caller),
      fun node member i owner => methods _ (wf.enabled.owners node (arena ▸ member) i owner)⟩
  · refine ⟨by rw [stack, instances]; exact wf.instances.count, fun waiting top member => ?_⟩
    have same := (returned (Or.inr waiting)).2
    rw [same] at waiting
    exact wf.instances.receiver waiting top (stack ▸ member)
  · refine ⟨by rw [arena, stack]; exact wf.anchored.linked, ?_, ?_, by rw [stack]; exact wf.anchored.below, ?_⟩
    · intro search run top member kind
      rw [arena, head, depth]
      exact wf.anchored.running (searching search) (unreturned run) top (stack ▸ member) kind
    · intro r top member
      rw [head, depth]
      exact wf.anchored.returned (returned r).1 top (stack ▸ member)
    · intro run frame member
      exact wf.anchored.top (unreturned run) frame (stack ▸ member)

/-- A call pushes a program or constructor frame that saves the caller's phase and effect
context, with an instance for the callee, and gives the callee the turn with no scope of its own. -/
theorem WellFormed.call {s t : SpecState} (wf : WellFormed s) (frame : CallFrame) (target : CoroutineId)
    (resting : Resting s.state.curr_cid_phase) (entered : Entered s.state.curr_cid_phase)
    (kind : frame.kind ≠ .EffectCall) (caller : frame.caller = s.state.curr)
    (savedPhase : frame.saved_phase = s.state.curr_cid_phase)
    (savedHead : frame.saved_effect_head = s.state.effect_head)
    (savedDepth : frame.saved_effect_depth = s.state.effect_local_depth)
    (unit : frame.expected_result = «starstream::UNIT_VALUE»)
    (arena : t.state.effect_arena = s.state.effect_arena) (head : t.state.effect_head = s.state.effect_head)
    (depth : t.state.effect_local_depth = 0) (curr : t.state.curr = target)
    (stack : t.state.call_stack = s.state.call_stack ++ [frame])
    (instances : t.state.instance_stack = s.state.instance_stack ++ [target])
    (methods : ∀ c, c ∈ s.state.enabled_methods → c ∈ t.state.enabled_methods)
    (live : target ≠ .Coord 0)
    (allocator : s.state.next_coordinator_id ≤ t.state.next_coordinator_id)
    (targets : AbiInitialized t) (lifecycle : MethodLifecycle t)
    (preserve : LiveOn s.state.utxo_lifecycle s.state.instance_stack →
      LiveOn t.state.utxo_lifecycle s.state.instance_stack)
    (callee : ∀ i, target = .Utxo i → target ∉ s.state.instance_stack ∧
      Quint.Map.get t.state.utxo_lifecycle target = .Live)
    (registered : Registered t.state.enabled_methods target)
    (pending : PendingResources t) (entry : PendingAttachment t) (types : ResourceTypes t)
    (abi : AbiState t)
    (output : t.state.curr ≠ .Coord 0 → (∀ i, OutputInvariant.Busy s i → OutputInvariant.Busy t i) → OutputInvariant t)
    (phase : Resting t.state.curr_cid_phase) (started : t.state.tx_phase ≠ .Loading) : WellFormed t := by
  refine ⟨fun l => (started l).elim, by rw [arena, head]; exact wf.links,
    fun _ => by rw [depth]; exact .base _ _, fun _ _ => ⟨depth, phase.2.1⟩, ?_, ?_, ?_, ?_, targets, lifecycle,
    wf.invocations.call resting kind caller savedPhase curr stack instances preserve callee, pending, entry, types, abi,
    output (curr ▸ live) (OutputInvariant.push (curr ▸ live) stack caller savedPhase), ?_⟩
  · rw [arena, stack]
    refine wf.saved.raise frame (savedPhase ▸ resting) (savedPhase ▸ entered) ⟨fun i token => ?_, ?_, ?_⟩
    · rw [savedDepth]; exact (wf.token i (caller.symm.trans token)).1
    · rw [savedHead]; exact wf.links.visible
    · rw [savedHead, savedDepth]; exact wf.localScopes resting.1
  · refine ⟨curr ▸ registered, fun other member i called => ?_,
      fun node member i owner => methods _ (wf.enabled.owners node (arena ▸ member) i owner)⟩
    rw [stack] at member
    rcases List.mem_append.mp member with old | new
    · exact methods _ (wf.enabled.callers other old i called)
    · rw [List.mem_singleton.mp new, caller] at called ⊢
      exact methods _ (wf.enabled.curr i called)
  · refine ⟨?_, fun waiting => (phase.running (Or.inr waiting)).elim⟩
    rw [stack, instances, calls_snoc, ite_eq_right kind, List.length_append, wf.instances.count]
    rfl
  · refine ⟨Int.le_trans wf.context.allocator allocator, ?_, arena ▸ wf.context.owners,
      fun eq => (live (curr.symm.trans eq)).elim⟩
    rw [instances, List.mem_append, List.mem_singleton]
    exact fun member => member.elim wf.context.instances (fun same => live same.symm)
  · refine ⟨?_, ?_, fun r => (phase.running r).elim, ?_, ?_⟩
    · rw [arena, stack]
      refine wf.anchored.linked.push frame ?_
      rw [savedHead, savedDepth]
      exact wf.anchored.running resting.1 resting.running
    · intro _ _ top member _
      rw [stack, List.getLast?_concat] at member
      obtain rfl := Option.some.inj (Option.mem_def.mp member)
      rw [head, depth, savedHead]
      exact .here
    · intro other member
      rw [stack, List.dropLast_concat] at member
      exact wf.anchored.units resting.running other member
    · intro _ top member
      rw [stack, List.getLast?_concat] at member
      obtain rfl := Option.some.inj (Option.mem_def.mp member)
      exact unit

/-- The caller receives what its callee returned: the call frame and its instance are popped
and the phase the frame saved becomes current. -/
theorem WellFormed.received {s t : SpecState} (wf : WellFormed s) (nonempty : 0 < s.state.call_stack.length)
    (pending : s.state.curr_cid_phase = .CallResultPending ∨ s.state.curr_cid_phase = .NewResourceHandlePending)
    (caller : («utils::last» s.state.call_stack).caller = s.state.curr)
    (nonToken : ∀ i, s.state.curr ≠ .Token i)
    (arena : t.state.effect_arena = s.state.effect_arena) (head : t.state.effect_head = s.state.effect_head)
    (depth : t.state.effect_local_depth = s.state.effect_local_depth) (curr : t.state.curr = s.state.curr)
    (stack : t.state.call_stack = s.state.call_stack.take (s.state.call_stack.length - 1))
    (instances : t.state.instance_stack = s.state.instance_stack.take (s.state.instance_stack.length - 1))
    (methods : t.state.enabled_methods = s.state.enabled_methods)
    (allocator : t.state.next_coordinator_id = s.state.next_coordinator_id)
    (phase : t.state.curr_cid_phase = («utils::last» s.state.call_stack).saved_phase)
    (started : t.state.tx_phase ≠ .Loading)
    (tokens : t.state.next_token_id = s.state.next_token_id)
    (types : t.state.token_type_ids = s.state.token_type_ids)
    (args : t.state.pending_resources = s.state.pending_resources)
    (targets : AbiInitialized t) (life : t.state.utxo_lifecycle = s.state.utxo_lifecycle)
    (next : t.state.next_utxo_id = s.state.next_utxo_id)
    (counts : t.state.abi_method_count = s.state.abi_method_count)
    (tx : t.state.tx_phase = s.state.tx_phase)
    (abi : AbiState t)
    (resolver : TypedBindings s.state.token_type_ids s.state.enabled_methods t.state.resource_resolver) : WellFormed t := by
  have resting : Resting t.state.curr_cid_phase := phase ▸ wf.saved.resting nonempty
  obtain ⟨savedHead, savedDepth⟩ := wf.anchored.returned (Or.inr pending) _ (lastOption nonempty)
  refine ⟨fun l => (started l).elim, by rw [arena, head]; exact wf.links, ?_,
    fun i turn => (nonToken i (curr.symm.trans turn)).elim, by rw [arena, stack]; exact wf.saved.pop _,
    .move methods (curr ▸ wf.enabled.curr) (stack ▸ wf.enabled.pop _) (arena ▸ wf.enabled.owners), ?_,
    ⟨allocator ▸ wf.context.allocator, fun member => wf.context.instances (List.mem_of_mem_take (instances ▸ member)),
      arena ▸ wf.context.owners, fun _ => ⟨resting.1, phase ▸ wf.saved.entered nonempty⟩⟩,
    targets, wf.lifecycle.keep methods life (fun l => (started l).elim),
    wf.invocations.pop nonempty stack
      (by rw [ite_eq_right (wf.instances.receiver pending _ (lastOption nonempty)), List.dropLast_eq_take, instances])
      (curr.trans caller.symm) phase (by rw [life, instances, ← List.dropLast_eq_take]; exact wf.invocations.below),
    Or.inl (args.trans (wf.pending.empty (by rcases pending with p | p <;> rw [p] <;> decide))),
    fun _ i turn => (nonToken i (curr.symm.trans turn)).elim,
    ⟨by
        rw [types, tokens]
        exact fun i lo hi => .inl (wf.types.typed (by rcases pending with p | p <;> rw [p] <;> decide) i lo hi),
      by rw [types, methods]; exact resolver,
      by rw [types, methods, args]; exact wf.types.arguments,
      fun c mem => Or.inl (by
        rw [types, methods]
        exact wf.types.ready (by rcases pending with p | p <;> rw [p] <;> decide) c
          (List.mem_of_mem_take (instances ▸ mem)))⟩,
    abi, wf.output.pop nonempty (.inr pending) stack (curr.trans caller.symm) phase next methods counts life tx,
    wf.anchored.pop nonempty arena stack (head.trans savedHead) (depth.trans savedDepth) resting.running⟩
  · intro _
    rw [arena, head, depth]
    exact wf.localScopes (by rcases pending with p | p <;> rw [p] <;> decide)
  · refine .pop nonempty stack ?_ resting
    have call := wf.instances.receiver pending _ (lastOption nonempty)
    have below := callsBelow nonempty
    have count := wf.instances.count
    rw [ite_eq_right call] at below ⊢
    rw [instances, List.length_take]
    omega

theorem WellFormed.push {s : SpecState} (wf : WellFormed s) (id : Int) (allowed : Allowed s .PushEffectHandlerFrame) :
    WellFormed (afterPush s id) := by
  obtain ⟨nonToken, resting⟩ := guestAllowed (Or.inl rfl) allowed
  exact ⟨fun l => (started allowed l).elim, wf.links.allocate id, fun _ => (wf.localScopes resting.1).allocate id,
    fun i hi => (nonToken i hi).elim, wf.saved.allocate id,
    .move rfl wf.enabled.curr wf.enabled.callers fun node member => by
      rcases List.mem_append.mp member with old | new
      · exact wf.enabled.owners node old
      · rw [List.mem_singleton.mp new]; exact wf.enabled.curr,
    ⟨wf.instances.count, wf.instances.receiver⟩,
    ⟨wf.context.allocator, wf.context.instances, (by
      intro node member
      rcases List.mem_append.mp member with old | new
      · exact wf.context.owners _ old
      · rw [List.mem_singleton.mp new]; exact notRoot allowed), wf.context.root⟩, wf.targets, wf.lifecycle,
    wf.invocations.same rfl rfl rfl rfl (fun _ => _root_.id),
    wf.pending, wf.attachment, ⟨wf.types.allocated, wf.types.bindings, wf.types.arguments, wf.types.instances⟩,
    wf.abi.idle (.inr (notRoot allowed)) rfl rfl wf.abi.lengths,
    wf.output.keep rfl rfl rfl rfl (.inl _root_.id) (fun _ => _root_.id),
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
  exact ⟨fun l => (started allowed l).elim, wf.links.parent lookup, fun _ => path.pop positive, fun k hk => (nonToken k hk).elim, wf.saved,
    ⟨wf.enabled.curr, wf.enabled.callers, wf.enabled.owners⟩,
    ⟨wf.instances.count, wf.instances.receiver⟩,
    wf.context.same rfl rfl rfl wf.context.root, wf.targets, wf.lifecycle,
    wf.invocations.same rfl rfl rfl rfl (fun _ => id),
    wf.pending, wf.attachment, ⟨wf.types.allocated, wf.types.bindings, wf.types.arguments, wf.types.instances⟩,
    wf.abi.idle (.inr (notRoot allowed)) rfl rfl wf.abi.lengths,
    wf.output.keep rfl rfl rfl rfl (.inl id) (fun _ => id),
    wf.anchored.linked,
    fun _ _ top member kind => Above.pop (head ▸ wf.anchored.running resting.1 resting.running top member kind) positive,
    fun r => (resting.running r).elim, wf.anchored.below, wf.anchored.top⟩

theorem WellFormed.add {s : SpecState} (wf : WellFormed s) (i : Int) (effect : String)
    (allowed : Allowed s .AddEffectHandler) (head : s.state.effect_head = some i) :
    WellFormed (afterAdd s i effect) := by
  obtain ⟨nonToken, resting⟩ := guestAllowed (Or.inr (Or.inl rfl)) allowed
  obtain ⟨j, rfl, -⟩ := (head ▸ wf.links).node
  exact ⟨fun l => (started allowed l).elim, wf.links.register j effect, fun _ => (wf.localScopes resting.1).register j effect,
    fun k hk => (nonToken k hk).elim, wf.saved.register j effect,
    .move rfl wf.enabled.curr wf.enabled.callers fun node member => by
      obtain ⟨old, present, owner⟩ := addOwner s j effect node member
      rw [owner]; exact wf.enabled.owners old present,
    ⟨wf.instances.count, wf.instances.receiver⟩,
    ⟨wf.context.allocator, wf.context.instances, (by
      intro node member
      obtain ⟨old, present, owner⟩ := addOwner s j effect node member
      rw [owner]; exact wf.context.owners old present), wf.context.root⟩, wf.targets, wf.lifecycle,
    wf.invocations.same rfl rfl rfl rfl (fun _ => id),
    wf.pending, wf.attachment, ⟨wf.types.allocated, wf.types.bindings, wf.types.arguments, wf.types.instances⟩,
    wf.abi.idle (.inr (notRoot allowed)) rfl rfl wf.abi.lengths,
    wf.output.keep rfl rfl rfl rfl (.inl id) (fun _ => id),
    wf.anchored.linked.transport (addKeeps s j effect),
    fun _ _ top member kind => (wf.anchored.running resting.1 resting.running top member kind).transport (addKeeps s j effect),
    fun r => (resting.running r).elim, wf.anchored.below, wf.anchored.top⟩

theorem WellFormed.raise {s : SpecState} (wf : WellFormed s) (effect : String) (args : List Int)
    (allowed : Allowed s .RaiseEffect) : WellFormed (afterRaise s effect args) := by
  obtain ⟨nonToken, resting⟩ := raiseAllowed allowed
  refine ⟨fun l => (started allowed l).elim, wf.links, fun h => (h rfl).elim, fun i hi => (nonToken i hi).elim,
    wf.saved.raise _ resting (enteredAllowed (Or.inr (Or.inr (Or.inr rfl))) allowed) ⟨fun i hi => (nonToken i hi).elim, wf.links.visible,
      wf.localScopes resting.1⟩,
    .move rfl wf.enabled.curr (fun frame member => by
      rcases List.mem_append.mp member with old | new
      · exact wf.enabled.callers frame old
      · rw [List.mem_singleton.mp new]; exact wf.enabled.curr) wf.enabled.owners,
    ⟨(calls_snoc _ _).trans wf.instances.count, fun h => (by rcases h with h | h <;> cases h)⟩,
    wf.context.same rfl rfl rfl (fun eq => (notRoot allowed eq).elim), wf.targets,
    wf.lifecycle.keep rfl rfl id,
    wf.invocations.raise resting effect args,
    Or.inl (wf.pending.clear allowed (by decide)),
    fun h => (nomatch h),
    wf.types.control allowed (by decide) rfl rfl rfl rfl rfl rfl,
    wf.abi.idle (.inr (notRoot allowed)) rfl rfl wf.abi.lengths,
    wf.output.keep rfl rfl rfl rfl (.inl id)
      (OutputInvariant.push (notRoot (s := s) allowed) rfl rfl rfl),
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
  exact ⟨fun l => (started allowed l).elim, wf.links.parent lookup, fun h => (h pending).elim, wf.token, wf.saved,
    ⟨wf.enabled.curr, wf.enabled.callers, wf.enabled.owners⟩, ⟨wf.instances.count, wf.instances.receiver⟩,
    wf.context.same rfl rfl rfl wf.context.root, wf.targets, wf.lifecycle,
    wf.invocations.same rfl rfl rfl rfl (fun _ => id),
    wf.pending, wf.attachment, ⟨wf.types.allocated, wf.types.bindings, wf.types.arguments, wf.types.instances⟩,
    wf.abi.idle (.inr (notRoot allowed)) rfl rfl wf.abi.lengths,
    wf.output.keep rfl rfl rfl rfl (.inl id) (fun _ => id),
    wf.anchored.linked, fun h => (h pending).elim, fun r => (pendingRuns pending r).elim,
    wf.anchored.below, wf.anchored.top⟩

theorem WellFormed.enter {s : SpecState} (wf : WellFormed s) (i id : Int) (effect : String) (args : List Int)
    (allowed : Allowed s .EnterEffectHandler) (kind : («utils::last» s.state.call_stack).kind = .EffectCall)
    (head : s.state.effect_head = some i) : WellFormed (afterEnter s i id effect args) := by
  have pending := searchAllowed (Or.inr rfl) allowed
  have nonempty := enterAllowed allowed
  obtain ⟨j, rfl, lookup⟩ := (head ▸ wf.links).node
  refine ⟨fun l => (started allowed l).elim, wf.links.parent lookup, fun _ => .base _ _, fun _ _ => ⟨rfl, fun h => by cases h⟩, wf.saved,
    .move rfl (wf.enabled.owners _ (List.mem_of_getElem? lookup)) wf.enabled.callers wf.enabled.owners,
    ⟨wf.instances.count, fun h => (by rcases h with h | h <;> cases h)⟩,
    wf.context.same rfl rfl rfl (fun _ => by simp [afterEnter, Entered]), wf.targets,
    wf.lifecycle.keep rfl rfl _root_.id,
    ⟨fun _ h => (h rfl).elim, wf.invocations.saved, wf.invocations.below,
      fun _ => wf.invocations.live (by rw [pending]; simp [Receiving]), wf.invocations.unique⟩,
    Or.inl (wf.pending.clear allowed (by decide)),
    fun h => (nomatch h),
    wf.types.control allowed (by decide) rfl rfl rfl rfl rfl rfl,
    wf.abi.idle (.inr (notRoot allowed)) rfl rfl wf.abi.lengths,
    wf.output.keep rfl rfl rfl rfl (.inl _root_.id)
      (fun _ active => ⟨wf.context.owners _ (List.mem_of_getElem? lookup),
        .inr (active.2.resolve_left (fun body => body.2.1.1 pending))⟩),
    wf.anchored.linked, ?_, fun r => (by rcases r with h | h | h <;> cases h),
    wf.anchored.below, fun _ => wf.anchored.top (pendingRuns pending)⟩
  intro _ _ top member other
  obtain rfl := Option.some.inj ((lastOption nonempty).symm.trans (Option.mem_def.mp member))
  exact absurd kind other

theorem WellFormed.exit {s : SpecState} (wf : WellFormed s) (result : List Int)
    (allowed : Allowed s .ExitEffectHandler) : WellFormed (afterExit s result) := by
  obtain ⟨nonToken, nonempty⟩ := exitAllowed allowed
  have context := wf.saved.top nonempty
  refine ⟨fun l => (started allowed l).elim, ⟨context.head, wf.links.stored⟩, fun _ => context.scopes, fun i hi => (nonToken i hi).elim, ?_,
    .move rfl wf.enabled.curr (stackAfterExit s result ▸ wf.enabled.result result) wf.enabled.owners,
    wf.instances.result nonempty result (stackAfterExit s result) rfl (fun h => (by rcases h with h | h <;> cases h)),
    wf.context.same rfl rfl rfl (fun _ => by simp [afterExit, Entered]), wf.targets,
    wf.lifecycle.keep rfl rfl id,
    wf.invocations.exit nonempty (by
      simp [Allowed, action_allowed, FieldRepresentation.get, getFrom] at allowed; exact allowed.2) result,
    Or.inl (wf.pending.clear allowed (by decide)),
    fun h => (nomatch h),
    wf.types.control allowed (by decide) rfl rfl rfl rfl rfl rfl,
    wf.abi.idle (.inr (notRoot allowed)) rfl rfl wf.abi.lengths,
    wf.output.exit nonempty (by
      simp [Allowed, action_allowed, FieldRepresentation.get, getFrom] at allowed; exact allowed.2) result,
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
  refine ⟨fun l => (started allowed l).elim, wf.links, fun _ => wf.localScopes (by rw [pending]; decide),
    fun i hi => ⟨depth.trans (context.idle i hi), resting.2.1⟩, ?_,
    .move rfl (wf.enabled.callers _ (lastFrame_mem nonempty)) (stackAfterResume s result ▸ wf.enabled.pop _)
      wf.enabled.owners,
    .pop nonempty (stackAfterResume s result) (by rw [ite_eq_left kind]; exact wf.instances.count) resting,
    wf.context.same rfl rfl rfl (fun _ => ⟨resting.1, wf.saved.entered nonempty⟩), wf.targets,
    wf.lifecycle.keep rfl rfl id,
    wf.invocations.pop nonempty (stackAfterResume s result) (by rw [ite_eq_left kind]; rfl) rfl rfl
      (wf.invocations.live (by rw [pending]; simp [Receiving])),
    Or.inl (wf.pending.clear allowed (by decide)),
    fun h => ((wf.saved.entered nonempty).2 h).elim,
    wf.types.control allowed (by decide) rfl rfl rfl rfl rfl rfl,
    wf.abi.idle (.inr (notRoot allowed)) rfl rfl wf.abi.lengths,
    wf.output.pop nonempty (.inl pending) (stackAfterResume s result) rfl rfl rfl rfl rfl rfl rfl,
    wf.anchored.pop nonempty rfl (stackAfterResume s result) head depth resting.running⟩
  rw [stackAfterResume]
  exact wf.saved.pop _

theorem WellFormed.receive {s : SpecState} (wf : WellFormed s) (result : List Int)
    (allowed : Allowed s .ReceiveCallResult) (caller : («utils::last» s.state.call_stack).caller = s.state.curr) :
    WellFormed (afterReceive s result) := by
  obtain ⟨nonToken, nonempty, pending⟩ := receiverAllowed (Or.inr (Or.inl ⟨rfl, rfl⟩)) allowed
  exact wf.received nonempty (Or.inl pending) caller nonToken rfl rfl rfl caller (stackAfterReceive s result)
    (popLast _) rfl rfl rfl (started (s := s) allowed) rfl rfl rfl wf.targets rfl rfl rfl rfl
    (wf.abi.idle (.inr (notRoot allowed)) rfl rfl wf.abi.lengths) wf.types.bindings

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
  exact ⟨fun l => (started allowed l).elim, wf.links, fun _ => head ▸ context.scopes, fun i hi => ⟨context.idle i hi, phase⟩,
    stackAfterReturn s result ▸ wf.saved.result _,
    .move rfl (wf.enabled.callers _ (lastFrame_mem nonempty)) (stackAfterReturn s result ▸ wf.enabled.result result)
      wf.enabled.owners,
    wf.instances.result nonempty result (stackAfterReturn s result) rfl fun _ => call,
    wf.context.same rfl rfl rfl (fun _ => by simp only [afterReturn, Entered]; split_ifs <;> simp), wf.targets,
    wf.lifecycle.finish result (started allowed) wf.targets,
    wf.invocations.finish nonempty
      ⟨searching, fun h => running (.inl h), fun h => running (.inr (.inl h)), fun h => running (.inr (.inr h))⟩
      (by intro eq; simp [Allowed, action_allowed, FieldRepresentation.get, getFrom, eq] at allowed) result,
    Or.inl (wf.pending.clear allowed (by decide)),
    (by intro h; simp only [afterReturn] at h; split_ifs at h),
    wf.types.control allowed (by decide) rfl rfl rfl rfl rfl rfl,
    wf.abi.idle (.inr (notRoot allowed)) rfl rfl wf.abi.lengths,
    wf.output.finish nonempty result,
    wf.anchored.finish nonempty result rfl (stackAfterReturn s result) head rfl
      (by simp only [afterReturn]; split_ifs <;> simp [Returned])⟩

local macro "fields" : tactic =>
  `(tactic| dsimp +instances only [FieldRepresentation.get, FieldRepresentation.setSingle, getFrom,
    setIn, id, CanonicalField.set, IteratedArrow.curry, IteratedArrow.uncurry,
    FieldUpdatePat.match, IteratedProd.patCmp, Option.elim, ↓reduceIte])

local macro "fields" "at" h:ident : tactic =>
  `(tactic| dsimp +instances only [FieldRepresentation.get, FieldRepresentation.setSingle, getFrom,
    setIn, id, CanonicalField.set, IteratedArrow.curry, IteratedArrow.uncurry,
    FieldUpdatePat.match, IteratedProd.patCmp, Option.elim, ↓reduceIte] at $h:ident)

private theorem tokenTarget {c : CoroutineId}
    (token : (match c with | .Token _ => true | _ => false) = true) (i : Int) : c ≠ .Utxo i := by
  rintro rfl; cases token

private theorem tokenLive {c : CoroutineId}
    (token : (match c with | .Token _ => true | _ => false) = true) : c ≠ .Coord 0 := by
  rintro rfl; cases token

/-- Method calls can neither invoke the transaction context nor start a token callback. -/
private theorem methodTarget {c : CoroutineId} {next : Int} (utxo : ∃ i, c = .Utxo i ∧ i < next) :
    c ≠ .Coord 0 ∧ ∀ i, c ≠ .Token i := by
  obtain ⟨i, rfl, _⟩ := utxo
  exact ⟨by simp, by simp⟩

/-- Coordinators are allocated from one. -/
private theorem freshLive {n : Int} (allocated : 1 ≤ n) : CoroutineId.Coord n ≠ .Coord 0 := by
  intro h; injection h with h; omega

private theorem WellFormed.currentUtxo {s : SpecState} (wf : WellFormed s)
    (utxo : «starstream::is_utxo» s.state.curr = true) :
    ∃ i, s.state.curr = .Utxo i ∧ i < s.state.next_utxo_id := by
  cases eq : s.state.curr <;> rw [eq] at utxo <;> try contradiction
  rw [← eq]
  exact (wf.targets _ (wf.enabled.curr _ eq)).1

/-- An arm that preserves the phase and stacks and may extend either table. -/
local macro "unchanged" wf:ident h:ident : tactic =>
  `(tactic| (
    obtain ⟨x, -, -, rest⟩ := $h
    have guards := rest
    repeat (replace rest := And.right rest)
    subst rest
    refine WellFormed.keep $wf rfl rfl rfl rfl rfl rfl ?_ rfl ?_ ?_ ?_ ($wf).pending ?_ ?_ ?_ ?_ (Or.inl rfl) ?_
    · first
      | exact fun _ member => member
      | exact fun _ member => putKeeps member
    · first
      | exact ($wf).targets
      | exact ($wf).targets.allocate
      | exact ($wf).targets.preload
    · first
      | exact ($wf).lifecycle.keep rfl rfl (fun l => l)
      | exact ($wf).lifecycle.keep rfl rfl (fun l => nomatch l)
      | exact ($wf).lifecycle.allocate rfl rfl id
      | exact ($wf).lifecycle.preload guards.1
          (($wf).allocatedUtxo _ (by have positive := guards.2.2.1; fields at positive; omega) (by simp [FieldRepresentation.get, getFrom]; omega)) rfl rfl
    · first
      | exact ($wf).invocations.same rfl rfl rfl rfl (fun _ => id)
      | exact ($wf).invocations.same rfl rfl rfl rfl (fun _ h => h.allocate)
    · first
      | exact ($wf).attachment
      | have loading := (($wf).loading guards.1).1
        exact fun pending => by cases loading.symm.trans pending
    · first
      | have loading := (($wf).loading guards.1).1
        refine ($wf).types.initType rfl (($wf).types.load _ (by rw [loading]; decide)) ?_ rfl rfl rfl rfl
        exact fun phase => by cases loading.symm.trans phase
      | exact ($wf).types.loadMethods rfl rfl rfl rfl rfl rfl rfl
          (fun _ m => putKeeps m)
      | refine ⟨?_, ?_, ($wf).types.arguments, ($wf).types.instances⟩
        · first
          | exact ($wf).types.allocated
          | exact fun l => nomatch l
        · first
          | exact ($wf).types.bindings
          | exact ($wf).types.bindings.put (($wf).types.bindings _ ((Quint.Map.mem_keys _ _).mp guards.2.1))
    · first
      | exact ⟨($wf).abi.lengths, ($wf).abi.cursor, ($wf).abi.pending⟩
      | exact ($wf).abi.idle (.inl guards.1) rfl rfl (($wf).abi.lengths.put rfl)
      | exact ($wf).abi.idle (.inl guards.1) rfl rfl (($wf).abi.lengths.append
          (($wf).targets _ (($wf).allocatedUtxo _ (by have positive := guards.2.2.1; fields at positive; omega)
            (by simp [FieldRepresentation.get, getFrom]; omega))).2.1)
      | exact ($wf).abi.advance guards.1 rfl rfl ($wf).abi.lengths
      | exact ($wf).abi.advance guards.2.1 rfl rfl ($wf).abi.lengths
      | exact ⟨($wf).abi.lengths, ($wf).abi.cursor, fun pos => by
          have off := guards.2.1; exact absurd (off ▸ pos) (Int.lt_irrefl 0)⟩
      | exact ($wf).abi.read guards.2.1 rfl rfl rfl (by fields; simp [Quint.List.replaceAt]) rfl rfl rfl rfl rfl
      | have doneExec := guards.2.1
        simp [finalization_allowed, execution_finished, FieldRepresentation.get, getFrom] at doneExec
        exact ($wf).abi.start doneExec.1 doneExec.2 rfl guards.2.2.1
          (by fields; simp) rfl rfl ($wf).abi.lengths
    · first
      | exact ($wf).output.keep rfl rfl rfl rfl (.inl id) (fun _ => id)
      | exact ($wf).output.keep rfl rfl rfl rfl
          (.inl (by
            have finished := guards.2.2.1
            simp [finalization_allowed, execution_finished, FieldRepresentation.get, getFrom] at finished
            intro l
            cases finished.1.symm.trans l)) (fun _ => id)
      | exact ($wf).output.update rfl rfl rfl rfl rfl (fun _ => id)
          (.inl ⟨rfl, OutputInvariant.insertedNonempty _ _⟩)
      | exact ($wf).output.allocate rfl rfl rfl rfl (.inr guards.2.2.1)
          (fun _ => id) (.inl ⟨guards.1, (Int.add_sub_cancel _ _).symm⟩)
    · first
      | exact fun l => ⟨l, rfl, (($wf).loading l).2.1⟩
      | intro l; contradiction
      | intro l
        refine ⟨l, rfl, ?_⟩
        have size := (($wf).loading l).2.1
        fields
        simp [Quint.List.length, Quint.List.replaceAt] at size ⊢
        omega))

private theorem bodyAllowed {s : SpecState} {op} (allowed : Allowed s op)
    (which : op = .EnterConstructor ∨ op = .EnterCall ∨ op = .YieldBegin ∨ op = .RegisterMethod) :
    s.state.curr_cid_phase ≠ .EffectHandlerExecuting := by
  intro eq
  rcases which with rfl | rfl | rfl | rfl <;>
    simp [Allowed, action_allowed, FieldRepresentation.get, getFrom, eq] at allowed

/-- An arm that only moves between resting phases, and may add keys to the method table. -/
local macro "moved" wf:ident rest:ident resting:ident run:ident allowed:ident : tactic =>
  `(tactic| (
    repeat (replace $rest := And.right $rest)
    subst $rest
    have body := bodyAllowed $allowed (by simp)
    refine WellFormed.keep $wf rfl rfl rfl rfl rfl rfl ?_ rfl ?_ ?lifecycle
      (($wf).invocations.move $resting body rfl rfl rfl rfl) ?pending (fun h => nomatch h) ?types
      ?abi ?output (Or.inr ⟨$resting, ?phase, notRoot $allowed⟩) (fun l => ($run l).elim)
    · first
      | exact fun _ member => member
      | exact fun _ member => putKeeps member
    · first
      | exact ($wf).targets
      | exact ($wf).targets.put (Int.le_refl _) (($wf).currentUtxo (by assumption))
    case abi =>
      refine ($wf).abi.idle (.inr (notRoot $allowed)) rfl rfl ?_
      first
      | exact ($wf).abi.lengths
      | exact ($wf).abi.lengths.put rfl
      | obtain ⟨i, eq, _⟩ := ($wf).currentUtxo (by assumption)
        exact ($wf).abi.lengths.append (($wf).targets _ (($wf).enabled.curr i eq)).2.1
    case output =>
      first
      | refine ($wf).output.keep rfl rfl rfl rfl
          (.inl id) (OutputInvariant.move rfl rfl ?_)
        refine ⟨⟨?_, ?_, ?_, ?_⟩, ?_⟩ <;> exact fun h => nomatch h
      | refine ($wf).output.update rfl rfl rfl rfl rfl
          (OutputInvariant.move rfl rfl ?_) ?_
        · refine ⟨⟨?_, ?_, ?_, ?_⟩, ?_⟩ <;> exact fun h => nomatch h
        · first | exact .inl ⟨rfl, OutputInvariant.insertedNonempty _ _⟩ | exact .inr ⟨rfl, rfl, rfl, rfl⟩
    case lifecycle =>
      first
      | exact ($wf).lifecycle.keep rfl rfl id
      | obtain ⟨i, eq, _⟩ := ($wf).currentUtxo (by assumption)
        exact ($wf).lifecycle.register (($wf).enabled.curr i eq) rfl rfl rfl
          (($wf).invocations.current $resting body eq)
    case pending =>
      first
      | exact Or.inl rfl
      | exact Or.inl (($wf).pending.clear $allowed (by decide))
      | exact Or.inl (by assumption)
    case phase => refine ⟨?_, ?_, ?_, ?_⟩ <;> exact fun h => nomatch h))

/-- An arm that pushes a call frame: leave the callee-specific obligations to the branch. -/
local macro "called" wf:ident rest:ident resting:ident entered:ident : tactic =>
  `(tactic| (
    repeat (replace $rest := And.right $rest)
    subst $rest
    refine WellFormed.call $wf _ _ $resting $entered ?kind rfl rfl rfl rfl rfl rfl rfl rfl rfl rfl rfl ?methods ?live ?allocator ?targets ?lifecycle ?preserve ?callee ?registered ?pending ?entry ?types
      ?abi ?output ?phase ?started
    case pending =>
      first
      | exact Or.inr ⟨rfl, _, rfl⟩
      | exact Or.inl (($wf).pending.empty ($entered).2)
    case kind => exact fun h => nomatch h
    case preserve => first | exact id | exact fun h => h.allocate
    case methods =>
      first
      | exact fun _ member => member
      | exact fun _ member => putKeeps member
    case allocator =>
      first
      | exact Int.le_refl _
      | exact Int.le_add_one (Int.le_refl _)
    case targets =>
      first
      | exact ($wf).targets
      | exact ($wf).targets.allocate
    case phase => refine ⟨?_, ?_, ?_, ?_⟩ <;> exact fun h => nomatch h))

/-- Every transition of the imported module preserves well-formedness. -/
theorem WellFormed.step {events : EventSet} {s t : SpecState} {branch : Label events}
    (wf : WellFormed s) (h : BridgeStep events s branch t) : WellFormed t := by
  cases branch
  case take =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take.ext.derived_eq, take.ext.tr] at h
    exact absurd trivial h
  case take_assert_signed_by =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_assert_signed_by.ext.derived_eq, take_assert_signed_by.ext.tr] at h
    unchanged wf h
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
    rfl
  case take_set_storage =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_set_storage.ext.derived_eq, take_set_storage.ext.tr] at h
    unchanged wf h
  case take_set_token_storage =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_set_token_storage.ext.derived_eq, take_set_token_storage.ext.tr] at h
    unchanged wf h
  case take_preload_method =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_preload_method.ext.derived_eq, take_preload_method.ext.tr] at h
    unchanged wf h
  case take_has_method =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_has_method.ext.derived_eq, take_has_method.ext.tr] at h
    unchanged wf h
  case take_upcast =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_upcast.ext.derived_eq, take_upcast.ext.tr] at h
    unchanged wf h
  case take_get_storage =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_get_storage.ext.derived_eq, take_get_storage.ext.tr] at h
    unchanged wf h
  case take_get_token_storage =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_get_token_storage.ext.derived_eq, take_get_token_storage.ext.tr] at h
    unchanged wf h
  case take_read_abi =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_read_abi.ext.derived_eq, take_read_abi.ext.tr] at h
    unchanged wf h
  case take_skip_consumed =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_skip_consumed.ext.derived_eq, take_skip_consumed.ext.tr] at h
    unchanged wf h
  case take_finalize_coordinator =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_finalize_coordinator.ext.derived_eq, take_finalize_coordinator.ext.tr] at h
    unchanged wf h
  case take_finish_transaction =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_finish_transaction.ext.derived_eq, take_finish_transaction.ext.tr] at h
    unchanged wf h
  case take_transaction_complete =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_transaction_complete.ext.derived_eq, take_transaction_complete.ext.tr] at h
    unchanged wf h
  case take_execution_complete =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_execution_complete.ext.derived_eq, take_execution_complete.ext.tr] at h
    unchanged wf h
  case take_enter_mint_24 =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_enter_mint_24.ext.derived_eq, take_enter_mint_24.ext.tr] at h
    exact absurd trivial h
  case take_attach_33 =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_attach_33.ext.derived_eq, take_attach_33.ext.tr] at h
    exact absurd trivial h
  case take_enter_attach_35 =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_enter_attach_35.ext.derived_eq, take_enter_attach_35.ext.tr] at h
    exact absurd trivial h
  case take_begin_execution_resources =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_begin_execution_resources.ext.derived_eq, take_begin_execution_resources.ext.tr] at h
    obtain ⟨x, -, -, -, loading, abi, -, loaded, rest⟩ := h
    have resting : Resting s.state.curr_cid_phase := by
      rw [(wf.loading loading).1]; refine ⟨?_, ?_, ?_, ?_⟩ <;> exact fun h => nomatch h
    have entered : Entered s.state.curr_cid_phase := by
      rw [(wf.loading loading).1]; exact ⟨fun h => (nomatch h), fun h => (nomatch h)⟩
    called wf rest resting entered
    case abi => exact wf.abi.idle (.inl loading) rfl rfl wf.abi.lengths
    case output => exact fun _ move => wf.output.keep rfl rfl rfl rfl (.inr abi) move
    case lifecycle => exact wf.lifecycle.keep rfl rfl (fun l => nomatch l)
    case callee => exact fun _ h => nomatch h
    case entry => exact fun _ _ h => nomatch h
    case live => exact freshLive wf.context.allocator
    case registered => exact fun i h => nomatch h
    case started => exact fun l => nomatch l
    case types =>
      exact wf.types.push entered.1 (.inl rfl) rfl rfl
        (wf.types.beginExecution entered.1 wf.allocatedUtxo _ loaded) rfl (fun _ m => m) (Or.inl .coord)
  case take_call_coordinator_resources =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_call_coordinator_resources.ext.derived_eq, take_call_coordinator_resources.ext.tr] at h
    obtain ⟨x, -, -, -, valid, allowed, rest⟩ := h
    have resting := restingAllowed (Or.inr (Or.inl rfl)) allowed
    have run := started allowed
    have entered := enteredAllowed (Or.inr (Or.inl rfl)) allowed
    let args := (match x with | .CallCoordinatorEvent e => e | _ => default).resources
    have bound : ∀ arg ∈ args, arg.kind ≠ 0 → handleKey s arg.handle ∈ s.state.resource_resolver ∧
        ∀ j, resolved s arg.handle ≠ .Coord j := by
      intro arg mem nonzero
      obtain ⟨i, hit⟩ := List.getElem?_of_mem mem
      have lt : i < args.length := (List.getElem?_eq_some_iff.mp hit).1
      have at_i : Quint.List.nth args i = arg := by
        rw [Quint.List.nth_eq, ite_eq_right (by omega), Int.toNat_natCast, hit]; rfl
      have guard := rest.2.1 i ((Quint.List.mem_indices ..).mpr ⟨by omega, by simpa [Quint.List.length]⟩)
      have nonneg : 0 ≤ arg.kind := by
        simp only [«starstream::valid_resources», Bool.and_eq_true, Quint.Set.forall_eq_true,
          decide_eq_true_eq] at valid
        rw [← at_i]
        exact (valid.2 i ((Quint.List.mem_indices ..).mpr ⟨by omega, by simpa [Quint.List.length]⟩)).1.1.2.1
      subst at_i
      rcases guard with zero | held
      · exact absurd zero nonzero
      · unfold has_resource at held
        simp [FieldRepresentation.get, getFrom] at held
        refine ⟨held.1, ?_⟩
        intro j eq
        have tag : «starstream::resource_argument_kind» (some (resolved s (Quint.List.nth args i).handle)) =
            (Quint.List.nth args i).kind := held.2
        rw [eq] at tag
        change -1 = _ at tag
        omega
    called wf rest resting entered
    case abi => exact wf.abi.idle (.inr (notRoot allowed)) rfl rfl wf.abi.lengths
    case output => exact fun _ move => wf.output.keep rfl rfl rfl rfl (.inl id) move
    case lifecycle => exact wf.lifecycle.keep rfl rfl id
    case callee => exact fun _ h => nomatch h
    case entry => exact fun _ _ h => nomatch h
    case live => exact freshLive wf.context.allocator
    case registered => exact fun i h => nomatch h
    case started => exact run
    case types =>
      exact wf.types.push entered.1 (.inl rfl) rfl rfl
        (wf.types.bindings.forward args (·.kind) (fun a => handleKey s a.handle) bound) rfl (fun _ m => m) (Or.inl .coord)
  case take_call_constructor =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_call_constructor.ext.derived_eq, take_call_constructor.ext.tr] at h
    obtain ⟨x, -, kind, allowed, rest⟩ := h
    have resting := restingAllowed (Or.inl rfl) allowed
    have run := started allowed
    have entered := enteredAllowed (Or.inl rfl) allowed
    cases x <;> try contradiction
    rename_i e
    cases minting : e.minting <;> simp only [minting, Bool.false_eq_true, ↓reduceIte] at rest
    · called wf rest resting entered
      case abi => exact wf.abi.idle (.inr (notRoot allowed)) rfl rfl (wf.abi.lengths.put rfl)
      case output =>
        exact fun active move => wf.output.allocate rfl rfl rfl rfl
          (.inl run) move (.inr ⟨active, .inl ⟨rfl, by change Resting .CtorEnterPending; simp [Resting], fun h => nomatch h⟩⟩)
      case lifecycle => exact wf.lifecycle.allocate rfl rfl id
      case callee =>
        intro _ _
        refine ⟨?_, Quint.Map.get_put_self ..⟩
        intro mem
        have allocated := (wf.types.ready entered.1 _ mem).utxo s.state.next_utxo_id rfl
        obtain ⟨i, eq, lt⟩ := (wf.targets _ allocated).1
        change CoroutineId.Utxo s.state.next_utxo_id = .Utxo i at eq
        cases eq
        exact (Int.lt_irrefl _ lt)
      case entry => exact fun h => nomatch h
      case live => exact fun h => nomatch h
      case registered => exact fun _ _ => Std.ExtTreeMap.mem_insert_self
      case types =>
        exact wf.types.push entered.1 (.inl rfl) rfl rfl wf.types.arguments rfl
          (fun _ m => putKeeps m) (Or.inl (.ofUtxo rfl Std.ExtTreeMap.mem_insert_self))
      case started => exact run
    · called wf rest resting entered
      case abi => exact wf.abi.idle (.inr (notRoot allowed)) rfl rfl wf.abi.lengths
      case output => exact fun _ move => wf.output.keep rfl rfl rfl rfl (.inl id) move
      case lifecycle => exact wf.lifecycle.keep rfl rfl id
      case callee => exact fun _ h => nomatch h
      case entry => exact fun h => nomatch h
      case live => exact fun h => nomatch h
      case registered => exact fun i h => nomatch h
      case started => exact run
      case types =>
        exact wf.types.push entered.1 (.inr ⟨rfl, rfl, rfl⟩) rfl rfl wf.types.arguments rfl
          (fun _ m => m) (Or.inr ⟨rfl, rfl, _, rfl⟩)
  case take_enter_mint_23 =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_enter_mint_23.ext.derived_eq, take_enter_mint_23.ext.tr] at h
    obtain ⟨x, -, -, allowed, rest⟩ := h
    have resting := restingAllowed (Or.inr (Or.inr (Or.inr (Or.inl rfl)))) allowed
    have run := started allowed
    moved wf rest resting run allowed
    case types => exact wf.types.initType rfl (wf.types.finishMint _) (fun _ => rfl) rfl rfl rfl rfl
  case take_enter_constructor =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_enter_constructor.ext.derived_eq, take_enter_constructor.ext.tr] at h
    obtain ⟨x, -, -, allowed, rest⟩ := h
    have resting := restingAllowed (Or.inr (Or.inr (Or.inr (Or.inl rfl)))) allowed
    have run := started allowed
    have utxo := rest.1
    moved wf rest resting run allowed
    case types => exact wf.types.move (Or.inr utxo) rfl rfl wf.types.bindings wf.types.arguments rfl (fun _ m => m)
  case take_yield_begin =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_yield_begin.ext.derived_eq, take_yield_begin.ext.tr] at h
    obtain ⟨x, -, -, allowed, rest⟩ := h
    have resting := restingAllowed (Or.inr (Or.inr (Or.inr (Or.inr (Or.inr (Or.inl rfl)))))) allowed
    have run := started allowed
    have utxo := rest.2.1
    moved wf rest resting run allowed
    case types => exact wf.types.move (Or.inr utxo) rfl rfl wf.types.bindings wf.types.arguments rfl (fun _ m => putKeeps m)
  case take_register_method =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_register_method.ext.derived_eq, take_register_method.ext.tr] at h
    obtain ⟨x, -, -, allowed, rest⟩ := h
    have resting := restingAllowed (Or.inr (Or.inr (Or.inr (Or.inr (Or.inr (Or.inr rfl)))))) allowed
    have run := started allowed
    have utxo := rest.1
    moved wf rest resting run allowed
    case types => exact wf.types.move (Or.inr utxo) rfl rfl wf.types.bindings wf.types.arguments rfl (fun _ m => putKeeps m)
  case take_enter_attach_34 =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_enter_attach_34.ext.derived_eq, take_enter_attach_34.ext.tr] at h
    obtain ⟨x, -, -, allowed, rest⟩ := h
    have resting := restingAllowed (Or.inr (Or.inr (Or.inr (Or.inr (Or.inl rfl))))) allowed
    have run := started allowed
    have pending : s.state.curr_cid_phase = .CallEnterPending := by
      simp [action_allowed, FieldRepresentation.get, getFrom] at allowed
      exact allowed.2
    have empty := Or.resolve_right wf.pending (by
      rintro ⟨_, i, eq⟩
      have token : (match s.state.curr with | .Token _ => true | _ => false) = true := rest.1
      rw [eq] at token
      contradiction)
    have owner : «starstream::is_utxo» (Quint.Map.get s.state.token_owners s.state.curr) = true ∧
        Quint.Map.get s.state.token_owners s.state.curr ∈ s.state.enabled_methods := by
      have token : (match s.state.curr with | .Token _ => true | _ => false) = true := rest.1
      cases hc : s.state.curr <;> rw [hc] at token <;> try contradiction
      rw [← hc]; exact (wf.attachment pending _ hc).2.2
    moved wf rest resting run allowed
    case types =>
      exact wf.types.move (Or.inl (by rw [pending]; decide)) rfl rfl
        (wf.types.bindings.put (.ofUtxo owner.1 owner.2)) wf.types.arguments rfl (fun _ m => m)
  case take_enter_call_resources =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_enter_call_resources.ext.derived_eq, take_enter_call_resources.ext.tr] at h
    obtain ⟨x, -, -, -, -, allowed, rest⟩ := h
    have resting := restingAllowed (Or.inr (Or.inr (Or.inr (Or.inr (Or.inl rfl))))) allowed
    have run := started allowed
    let args := (match x with | .EnterCallEvent e => e | _ => default).resources
    moved wf rest resting run allowed
    case types =>
      refine wf.types.move (Or.inl (pastCtor (by decide) allowed)) rfl rfl
        (wf.types.bindings.enter wf.types.arguments _ (fun i => handleKey s (Quint.List.nth args i).handle)) ?_ rfl (fun _ m => m)
      intro c mem
      change some c ∈ «starstream::empty_pending_resources» at mem
      simp [«starstream::empty_pending_resources»] at mem
  case take_receive_new_resource_handle =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_receive_new_resource_handle.ext.derived_eq, take_receive_new_resource_handle.ext.tr] at h
    obtain ⟨x, -, -, allowed, caller, -, rfl⟩ := h
    obtain ⟨nonToken, nonempty, pending⟩ := receiverAllowed (Or.inr (Or.inr ⟨rfl, rfl⟩)) allowed
    exact wf.received nonempty (Or.inr pending) caller nonToken rfl rfl rfl rfl (popLast _)
      (popLast _) rfl rfl rfl (started (s := s) allowed) rfl rfl rfl wf.targets rfl rfl rfl rfl
      (wf.abi.idle (.inr (notRoot allowed)) rfl rfl wf.abi.lengths) (wf.types.bindings.put (wf.types.top (pastCtor (by decide) allowed)))
  case take_call_method =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_call_method.ext.derived_eq, take_call_method.ext.tr] at h
    obtain ⟨x, -, -, allowed, -, -, bound, enabled, idle, rest⟩ := h
    have targetLive := rest.1
    have resting := restingAllowed (Or.inr (Or.inr (Or.inl rfl))) allowed
    have run := started allowed
    have entered := enteredAllowed (Or.inr (Or.inr (Or.inl rfl))) allowed
    have registered := registeredOfMethod enabled
    obtain ⟨live, nonToken⟩ := methodTarget (wf.targets _ registered).1
    called wf rest resting entered
    case abi => exact wf.abi.idle (.inr (notRoot allowed)) rfl rfl wf.abi.lengths
    case output => exact fun _ move => wf.output.keep rfl rfl rfl rfl (.inl id) move
    case lifecycle => exact wf.lifecycle.keep rfl rfl id
    case callee => exact fun _ _ => ⟨fun mem => idle ((inInstanceSet _ _).mpr mem), targetLive⟩
    case live => exact live
    case entry => exact fun _ i h => (nonToken i h).elim
    case registered => exact fun _ _ => registered
    case started => exact run
    case types => exact wf.types.push entered.1 (.inl rfl) rfl rfl wf.types.arguments rfl (fun _ m => m) (Or.inl (wf.types.bindings _ ((Quint.Map.mem_keys _ _).mp bound)))
  case take_attach_32 =>
    simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_attach_32.ext.derived_eq, take_attach_32.ext.tr] at h
    obtain ⟨x, -, -, allowed, -, receiver, destination, token, owner, rest⟩ := h
    have resting := restingAllowed (Or.inr (Or.inr (Or.inl rfl))) allowed
    have run := started allowed
    have entered := enteredAllowed (Or.inr (Or.inr (Or.inl rfl))) allowed
    called wf rest resting entered
    case abi => exact wf.abi.idle (.inr (notRoot allowed)) rfl rfl wf.abi.lengths
    case output => exact fun _ move => wf.output.keep rfl rfl rfl rfl (.inl id) move
    case lifecycle => exact wf.lifecycle.keep rfl rfl id
    case callee => exact fun i eq => (tokenTarget token i eq).elim
    case entry =>
      intro _ i eq
      refine ⟨Std.ExtTreeMap.mem_insert_self, (wf.types.bindings _ ((Quint.Map.mem_keys _ _).mp receiver)).token i eq, ?_, ?_⟩
      · exact (congrArg «starstream::is_utxo» (Quint.Map.get_put_self _ _ _)).trans owner
      · have dest := wf.types.bindings _ ((Quint.Map.mem_keys _ _).mp destination)
        exact Eq.mpr (congrArg (fun c => c ∈ s.state.enabled_methods)
          (Quint.Map.get_put_self _ _ _)) (dest.enabled owner)
    case live => exact tokenLive token
    case registered => exact fun i utxo => (tokenTarget token i utxo).elim
    case started => exact run
    case types => exact wf.types.push entered.1 (.inl rfl) rfl rfl wf.types.arguments rfl (fun _ m => m) (Or.inl (wf.types.bindings _ ((Quint.Map.mem_keys _ _).mp receiver)))

/-- The states the imported module reaches from a fresh transaction, whatever events it is given.
This is at least the specification's reachable set, and can be larger: where a Quint operation
is undefined the import returns a default, so the module has steps Quint does not. That is the
safe direction for an invariant. It does not show that a state is reachable in Quint. -/
inductive Reachable : SpecState → Prop
  | fresh {s : SpecState} (start : Fresh s) : Reachable s
  | step {events : EventSet} {s t : SpecState} {branch : Label events} (before : Reachable s)
      (step : BridgeStep events s branch t) : Reachable t

theorem Reachable.wellFormed {s : SpecState} (reachable : Reachable s) : WellFormed s := by
  induction reachable with
  | fresh start => exact .initial start
  | step _ step wf => exact wf.step step

end TraceRefinement
