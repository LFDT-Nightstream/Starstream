import TraceRefinement.Spec.ResourceSteps
import TraceRefinement.Spec.Abi
import TraceRefinement.Spec.Invocations
import TraceRefinement.Spec.Output

/-! What every state of the specification satisfies, whatever circuit it is compared
with: the transitions preserve it, and the initial state has it. -/

open Starstream

namespace TraceRefinement

set_option maxRecDepth 8192

/-- Only coordinator entry can have outstanding resource arguments. -/
def PendingResources (s : SpecState) : Prop :=
  s.pending_resources = empty_pending_resources ∨
    (s.curr_cid_phase = .CallEnterPending ∧ ∃ i, s.curr = .Coord i)

theorem PendingResources.empty {s : SpecState} (h : PendingResources s)
    (past : s.curr_cid_phase ≠ .CallEnterPending) :
    s.pending_resources = empty_pending_resources :=
  h.resolve_right fun p => past p.1

/-- Inductive invariant over the specification.

`WellFormed` tracks structural properties of the effect arena, call stack, instance stack
and output scan. The simulation proofs combine its map membership and list bounds with
`Represents`, action guards and circuit constraints to show that lookups
are defined on simulated steps. -/
structure WellFormed (s : SpecState) : Prop where
  loading : s.tx_phase = .Loading → s.curr_cid_phase = .Executing ∧
    Slots.length s.tx_inputs = s.next_utxo_id ∧ s.effect_local_depth = 0
  links : ArenaLinks s.effect_arena s.effect_head
  localScopes : s.curr_cid_phase ≠ .EffectHandlerPending →
    LocalScopes s.effect_arena s.effect_head s.effect_local_depth
  token : TokenIdle s
  saved : SavedFrames s.effect_arena s.call_stack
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
    (hi : i < s.next_utxo_id) : CoroutineId.Utxo i ∈ s.enabled_methods :=
  (wf.output i lo hi).1

/-- Execution-only replay starts empty. Transaction replay preloads only token owners and signers. -/
def Fresh (s : SpecState) : Prop :=
  (s = new_tx ∨
      ∃ owners signers, s = new_transaction owners signers)

theorem WellFormed.initial {s : SpecState} (fresh : Fresh s) : WellFormed s := by
  have start : ∃ count owners signers, s =
      { new_tx with preloaded_tokens := count, token_owners := owners, tx_signers := signers } := by
    rcases fresh with start | ⟨owners, signers, start⟩
    · exact ⟨0, new_tx.token_owners, (∅ : Std.ExtHashSet _), start⟩
    · exact ⟨_, (new_transaction owners signers).token_owners, signers, start⟩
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
  · unfold AbiInitialized; rw [start]; intro _ member; simp [new_tx] at member
  · unfold MethodLifecycle; rw [start]; intro _ member; simp [new_tx] at member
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
    · rw [start]; intro _ member; simp [new_tx] at member
    · rw [start]; intro c mem; simp [new_tx, empty_pending_resources] at mem
    · rw [start]; intro _ mem; cases mem
  · constructor
    · unfold AbiLengths; rw [start]; intro _ mem; simp [new_tx] at mem
    · rw [start]; exact Int.le_refl 0
    · rw [start]; intro pos; exact absurd pos (Int.lt_irrefl 0)
  · unfold OutputInvariant; rw [start]; intro _ lo hi; exact absurd hi (Int.not_lt.mpr lo)
  · rw [start]; exact List.isChain_nil
  · rw [start]; intro _ _ top member; cases member
  · rw [start]; intro _ top member; cases member
  · rw [start]; intro frame member; cases member
  · rw [start]; intro _ frame member; cases member

/-- Only a running transaction takes an opcode. -/
private theorem runningAllowed {s : SpecState} {op : GuestOp} (allowed : Allowed s op) : s.tx_phase = .Running := by
  cases op <;> simp_all [Allowed, guest_allowed, is_token]

private theorem notRoot {s : SpecState} {op : GuestOp} (allowed : Allowed s op) : s.curr ≠ .Coord 0 := by
  cases op <;> simp_all [Allowed, guest_allowed, is_token]

/-- So an opcode never runs while the transaction is loading, which is what the `loading` part of
`WellFormed` asks about. -/
private theorem started {s : SpecState} {op : GuestOp} (allowed : Allowed s op) : s.tx_phase ≠ .Loading := by
  rw [runningAllowed allowed]; exact fun h => nomatch h

/-- Only constructor entry can run while the newly allocated token lacks a type. -/
private theorem pastCtor {s : SpecState} {op : GuestOp} (other : op ≠ .EnterConstructor)
    (allowed : Allowed s op) : s.curr_cid_phase ≠ .CtorEnterPending := by
  intro phase
  cases op <;> simp_all [Allowed, guest_allowed, is_token, guest_executing]

theorem PendingResources.clear {s : SpecState} {op : GuestOp} (h : PendingResources s)
    (allowed : Allowed s op) (other : op ≠ .EnterCall) :
    s.pending_resources = empty_pending_resources := by
  apply h.empty
  intro phase
  cases op <;> simp_all [Allowed, guest_allowed, is_token, guest_executing]

/-- Control transfers leave token types, resource arguments and instances in place. -/
private theorem ResourceTypes.control {s t : SpecState} {op : GuestOp} (h : ResourceTypes s)
    (allowed : Allowed s op) (other : op ≠ .EnterConstructor)
    (tokens : t.next_token_id = s.next_token_id) (types : t.token_type_ids = s.token_type_ids)
    (resolver : t.resource_resolver = s.resource_resolver)
    (args : t.pending_resources = s.pending_resources)
    (stack : t.instance_stack = s.instance_stack)
    (methods : t.enabled_methods = s.enabled_methods) : ResourceTypes t :=
  h.move (Or.inl (pastCtor other allowed)) tokens types
    (resolver ▸ h.bindings) (args ▸ h.arguments) stack (fun _ m => methods ▸ m)

/-- The opcodes that start or enter a call, or register methods, run in a resting phase. -/
private theorem restingAllowed {s : SpecState} {op : GuestOp}
    (which : op = .NewUtxo ∨ op = .CallCoordinator ∨ op = .CallMethod ∨ op = .EnterConstructor ∨ op = .EnterCall ∨
      op = .YieldBegin ∨ op = .RegisterMethod)
    (allowed : Allowed s op) : Resting s.curr_cid_phase := by
  rcases which with rfl | rfl | rfl | rfl | rfl | rfl | rfl <;> cases hc : s.curr <;>
    cases hp : s.curr_cid_phase <;>
    simp_all [Allowed, guest_allowed, is_token, Resting]

/-- An opcode that pushes a frame runs in a coroutine that has entered its body. -/
private theorem enteredAllowed {s : SpecState} {op : GuestOp}
    (which : op = .NewUtxo ∨ op = .CallCoordinator ∨ op = .CallMethod ∨ op = .RaiseEffect)
    (allowed : Allowed s op) : Entered s.curr_cid_phase := by
  rcases which with rfl | rfl | rfl | rfl <;> cases hc : s.curr <;>
    cases hp : s.curr_cid_phase <;>
    simp_all [Allowed, guest_allowed, is_token, Entered]

/-- What `guest_allowed, is_token` grants an opcode that tokens cannot run. -/
private theorem guestAllowed {s : SpecState} {op : GuestOp}
    (which : op = .PushEffectHandlerFrame ∨ op = .AddEffectHandler ∨ op = .PopEffectHandlerFrame)
    (allowed : Allowed s op) :
    (∀ i, s.curr ≠ .Token i) ∧ Resting s.curr_cid_phase := by
  rcases which with rfl | rfl | rfl <;> cases hc : s.curr <;> cases hp : s.curr_cid_phase <;>
    simp_all [Allowed, guest_allowed, is_token, guest_executing, Resting]

private theorem raiseAllowed {s : SpecState} (allowed : Allowed s .RaiseEffect) :
    (∀ i, s.curr ≠ .Token i) ∧ Resting s.curr_cid_phase := by
  cases hc : s.curr <;> cases hp : s.curr_cid_phase <;>
    simp_all [Allowed, guest_allowed, is_token, Resting]

private theorem searchAllowed {s : SpecState} {op : GuestOp}
    (which : op = .SkipEffectHandler ∨ op = .EnterEffectHandler) (allowed : Allowed s op) :
    s.curr_cid_phase = .EffectHandlerPending := by
  rcases which with rfl | rfl <;> cases hc : s.curr <;> cases hp : s.curr_cid_phase <;>
    simp_all [Allowed, guest_allowed, is_token]

private theorem exitAllowed {s : SpecState} (allowed : Allowed s .ExitEffectHandler) :
    (∀ i, s.curr ≠ .Token i) ∧ 0 < s.call_stack.length := by
  cases hc : s.curr <;> cases hp : s.curr_cid_phase <;>
    simp_all [Allowed, guest_allowed, is_token, List.length_pos_iff]

private theorem receiverAllowed {s : SpecState} {op : GuestOp} {phase : CurrPhase}
    (which : (op = .ResumeEffect ∧ phase = .EffectResumePending) ∨ (op = .ReceiveCallResult ∧ phase = .CallResultPending) ∨
      (op = .ReceiveNewResourceHandle ∧ phase = .NewResourceHandlePending))
    (allowed : Allowed s op) :
    (∀ i, s.curr ≠ .Token i) ∧ 0 < s.call_stack.length ∧ s.curr_cid_phase = phase := by
  rcases which with ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ <;> cases hc : s.curr <;>
    cases hp : s.curr_cid_phase <;>
    simp_all [Allowed, guest_allowed, is_token, List.length_pos_iff]

private theorem returnAllowed {s : SpecState} (allowed : Allowed s .Return) :
    0 < s.call_stack.length ∧ s.curr_cid_phase ≠ .EffectHandlerPending ∧
      ¬Returned s.curr_cid_phase := by
  cases hc : s.curr <;> cases hp : s.curr_cid_phase <;>
    simp_all [Allowed, guest_allowed, is_token, Returned, List.length_pos_iff]

private theorem enterAllowed {s : SpecState} (allowed : Allowed s .EnterEffectHandler) :
    0 < s.call_stack.length := by
  cases hc : s.curr <;> cases hp : s.curr_cid_phase <;>
    simp_all [Allowed, guest_allowed, is_token, List.length_pos_iff]

private theorem pendingRuns {phase : CurrPhase} (pending : phase = .EffectHandlerPending) : ¬Returned phase := by
  subst pending; intro r; rcases r with h | h | h <;> cases h

/-- An allocated head as a list index. -/
private theorem ArenaLinks.node {arena : List EffectScope} {i : Int} (links : ArenaLinks arena (some i)) :
    ∃ j : Nat, i = j ∧ arena[j]? = some (Slots.nth arena i) := by
  obtain ⟨lo, hi⟩ := links.visible i rfl
  refine ⟨i.toNat, by omega, ?_⟩
  have lt : i.toNat < arena.length := by omega
  simp [Slots.nth, List.getD_eq_getElem?_getD, lt, show ¬i < 0 by omega]

/-- A step can change resting phases and extend the method and owner tables while
preserving the stacks, turn and effect context. -/
theorem WellFormed.keep {s t : SpecState} (wf : WellFormed s)
    (arena : t.effect_arena = s.effect_arena) (head : t.effect_head = s.effect_head)
    (depth : t.effect_local_depth = s.effect_local_depth) (curr : t.curr = s.curr)
    (stack : t.call_stack = s.call_stack)
    (instances : t.instance_stack = s.instance_stack)
    (methods : ∀ c, c ∈ s.enabled_methods → c ∈ t.enabled_methods)
    (allocator : t.next_coordinator_id = s.next_coordinator_id)
    (targets : AbiInitialized t) (lifecycle : MethodLifecycle t)
    (invocations : Invocations t) (pending : PendingResources t) (attachment : PendingAttachment t) (types : ResourceTypes t)
    (abi : AbiState t)
    (output : OutputInvariant t)
    (phase : t.curr_cid_phase = s.curr_cid_phase ∨
      (Resting s.curr_cid_phase ∧ Resting t.curr_cid_phase ∧ s.curr ≠ .Coord 0))
    (loading : t.tx_phase = .Loading →
      s.tx_phase = .Loading ∧ t.curr_cid_phase = s.curr_cid_phase ∧
      Slots.length t.tx_inputs = t.next_utxo_id) : WellFormed t := by
  have searching : t.curr_cid_phase ≠ .EffectHandlerPending → s.curr_cid_phase ≠ .EffectHandlerPending := by
    rcases phase with same | ⟨before, _⟩
    · rw [same]; exact id
    · exact fun _ => before.1
  have returned : Returned t.curr_cid_phase →
      Returned s.curr_cid_phase ∧ t.curr_cid_phase = s.curr_cid_phase := by
    rcases phase with same | ⟨_, after, _⟩
    · exact fun r => ⟨same ▸ r, same⟩
    · exact fun r => (after.running r).elim
  have unreturned : ¬Returned t.curr_cid_phase → ¬Returned s.curr_cid_phase := by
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
    (resting : Resting s.curr_cid_phase) (entered : Entered s.curr_cid_phase)
    (kind : frame.kind ≠ .EffectCall) (caller : frame.caller = s.curr)
    (savedPhase : frame.saved_phase = s.curr_cid_phase)
    (savedHead : frame.saved_effect_head = s.effect_head)
    (savedDepth : frame.saved_effect_depth = s.effect_local_depth)
    (unit : frame.expected_result = UNIT_VALUE)
    (arena : t.effect_arena = s.effect_arena) (head : t.effect_head = s.effect_head)
    (depth : t.effect_local_depth = 0) (curr : t.curr = target)
    (stack : t.call_stack = s.call_stack ++ [frame])
    (instances : t.instance_stack = s.instance_stack ++ [target])
    (methods : ∀ c, c ∈ s.enabled_methods → c ∈ t.enabled_methods)
    (live : target ≠ .Coord 0)
    (allocator : s.next_coordinator_id ≤ t.next_coordinator_id)
    (targets : AbiInitialized t) (lifecycle : MethodLifecycle t)
    (preserve : LiveOn s.utxo_lifecycle s.instance_stack →
      LiveOn t.utxo_lifecycle s.instance_stack)
    (callee : ∀ i, target = .Utxo i → target ∉ s.instance_stack ∧
      Table.get t.utxo_lifecycle target = .Live)
    (registered : Registered t.enabled_methods target)
    (pending : PendingResources t) (entry : PendingAttachment t) (types : ResourceTypes t)
    (abi : AbiState t)
    (output : t.curr ≠ .Coord 0 → (∀ i, OutputInvariant.Busy s i → OutputInvariant.Busy t i) → OutputInvariant t)
    (phase : Resting t.curr_cid_phase) (started : t.tx_phase ≠ .Loading) : WellFormed t := by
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
theorem WellFormed.received {s t : SpecState} (wf : WellFormed s) (nonempty : 0 < s.call_stack.length)
    (pending : s.curr_cid_phase = .CallResultPending ∨ s.curr_cid_phase = .NewResourceHandlePending)
    (caller : (Slots.last s.call_stack).caller = s.curr)
    (nonToken : ∀ i, s.curr ≠ .Token i)
    (arena : t.effect_arena = s.effect_arena) (head : t.effect_head = s.effect_head)
    (depth : t.effect_local_depth = s.effect_local_depth) (curr : t.curr = s.curr)
    (stack : t.call_stack = s.call_stack.take (s.call_stack.length - 1))
    (instances : t.instance_stack = s.instance_stack.take (s.instance_stack.length - 1))
    (methods : t.enabled_methods = s.enabled_methods)
    (allocator : t.next_coordinator_id = s.next_coordinator_id)
    (phase : t.curr_cid_phase = (Slots.last s.call_stack).saved_phase)
    (started : t.tx_phase ≠ .Loading)
    (tokens : t.next_token_id = s.next_token_id)
    (types : t.token_type_ids = s.token_type_ids)
    (args : t.pending_resources = s.pending_resources)
    (targets : AbiInitialized t) (life : t.utxo_lifecycle = s.utxo_lifecycle)
    (next : t.next_utxo_id = s.next_utxo_id)
    (counts : t.abi_method_count = s.abi_method_count)
    (tx : t.tx_phase = s.tx_phase)
    (abi : AbiState t)
    (resolver : TypedBindings s.token_type_ids s.enabled_methods t.resource_resolver) : WellFormed t := by
  have resting : Resting t.curr_cid_phase := phase ▸ wf.saved.resting nonempty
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
    (positive : 0 < s.effect_local_depth) (head : s.effect_head = some i) :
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

theorem WellFormed.add {s : SpecState} (wf : WellFormed s) (i : Int) (effect : EventIdentity)
    (allowed : Allowed s .AddEffectHandler) (head : s.effect_head = some i) :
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

theorem WellFormed.raise {s : SpecState} (wf : WellFormed s) (effect : EventIdentity) (args : List Int)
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
    rw [show (afterRaise s effect args).call_stack.dropLast = s.call_stack from List.dropLast_concat] at member
    exact wf.anchored.units resting.running frame member
  · intro _ frame member
    rw [show (afterRaise s effect args).call_stack.getLast? = some _ from List.getLast?_concat] at member
    obtain rfl := Option.some.inj (Option.mem_def.mp member)
    rfl

theorem WellFormed.skip {s : SpecState} (wf : WellFormed s) (i : Int) (allowed : Allowed s .SkipEffectHandler)
    (head : s.effect_head = some i) : WellFormed (afterSkip s i) := by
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

theorem WellFormed.enter {s : SpecState} (wf : WellFormed s) (i id : Int) (effect : EventIdentity) (args : List Int)
    (allowed : Allowed s .EnterEffectHandler) (kind : (Slots.last s.call_stack).kind = .EffectCall)
    (head : s.effect_head = some i) : WellFormed (afterEnter s i id effect args) := by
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
      simp [Allowed, guest_allowed, is_token] at allowed; exact allowed.2) result,
    Or.inl (wf.pending.clear allowed (by decide)),
    fun h => (nomatch h),
    wf.types.control allowed (by decide) rfl rfl rfl rfl rfl rfl,
    wf.abi.idle (.inr (notRoot allowed)) rfl rfl wf.abi.lengths,
    wf.output.exit nonempty (by
      simp [Allowed, guest_allowed, is_token] at allowed; exact allowed.2) result,
    wf.anchored.finish nonempty result rfl (stackAfterExit s result) rfl rfl (Or.inl rfl)⟩
  rw [stackAfterExit]
  exact wf.saved.result _

theorem WellFormed.resume {s : SpecState} (wf : WellFormed s) (result : List Int)
    (allowed : Allowed s .ResumeEffect) (kind : (Slots.last s.call_stack).kind = .EffectCall) :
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
    (allowed : Allowed s .ReceiveCallResult) (caller : (Slots.last s.call_stack).caller = s.curr) :
    WellFormed (afterReceive s result) := by
  obtain ⟨nonToken, nonempty, pending⟩ := receiverAllowed (Or.inr (Or.inl ⟨rfl, rfl⟩)) allowed
  exact wf.received nonempty (Or.inl pending) caller nonToken rfl rfl rfl caller (stackAfterReceive s result)
    (popLast _) rfl rfl rfl (started (s := s) allowed) rfl rfl rfl wf.targets rfl rfl rfl rfl
    (wf.abi.idle (.inr (notRoot allowed)) rfl rfl wf.abi.lengths) wf.types.bindings

/-- A return hands the turn back with the local depth the frame saved. The head needs no
restoring: with no scope of its own left open, the callee sees the head it was called with. -/
theorem WellFormed.return {s : SpecState} (wf : WellFormed s) (result : List Int) (allowed : Allowed s .Return)
    (kind : (Slots.last s.call_stack).kind = .ProgramCall ∨
      (Slots.last s.call_stack).kind = .ConstructorCall)
    (balanced : s.effect_local_depth = 0) : WellFormed (afterReturn s result) := by
  obtain ⟨nonempty, searching, running⟩ := returnAllowed allowed
  have context := wf.saved.top nonempty
  have head : s.effect_head = (Slots.last s.call_stack).saved_effect_head :=
    (wf.anchored.running searching running _ (lastOption nonempty)
      (by rcases kind with h | h <;> rw [h] <;> decide)).grounded balanced
  have phase : (afterReturn s result).curr_cid_phase ≠ .EffectResumePending := by
    simp only [afterReturn]; split_ifs <;> decide
  have call : (Slots.last s.call_stack).kind ≠ .EffectCall := by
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
      (by intro eq; simp [Allowed, guest_allowed, is_token, eq] at allowed) result,
    Or.inl (wf.pending.clear allowed (by decide)),
    (by intro h; simp only [afterReturn] at h; split_ifs at h),
    wf.types.control allowed (by decide) rfl rfl rfl rfl rfl rfl,
    wf.abi.idle (.inr (notRoot allowed)) rfl rfl wf.abi.lengths,
    wf.output.finish nonempty result,
    wf.anchored.finish nonempty result rfl (stackAfterReturn s result) head rfl
      (by simp only [afterReturn]; split_ifs <;> simp [Returned])⟩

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
    (utxo : is_utxo s.curr = true) :
    ∃ i, s.curr = .Utxo i ∧ i < s.next_utxo_id := by
  cases eq : s.curr <;> rw [eq] at utxo <;> try contradiction
  rw [← eq]
  exact (wf.targets _ (wf.enabled.curr _ eq)).1

/-- An arm that preserves the phase and stacks and may extend either table. -/
local macro "unchanged" wf:ident h:ident : tactic =>
  `(tactic| (
    have rest := $h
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
          (($wf).allocatedUtxo _ (by have positive := guards.2.2.1; omega) (by omega)) rfl rfl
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
          | exact ($wf).types.bindings.put (($wf).types.bindings _ guards.2.1)
    · first
      | exact ⟨($wf).abi.lengths, ($wf).abi.cursor, ($wf).abi.pending⟩
      | exact ($wf).abi.idle (.inl guards.1) rfl rfl (($wf).abi.lengths.put rfl)
      | exact ($wf).abi.idle (.inl guards.1) rfl rfl (($wf).abi.lengths.append
          (($wf).targets _ (($wf).allocatedUtxo _ (by have positive := guards.2.2.1; omega)
            (by omega))).2.1)
      | exact ($wf).abi.advance guards.2.2.1 rfl rfl ($wf).abi.lengths
      | exact ⟨($wf).abi.lengths, ($wf).abi.cursor, fun pos => by
          have off := guards.2.2.2.1; exact absurd (off ▸ pos) (Int.lt_irrefl 0)⟩
      | exact ($wf).abi.read guards.2.1 rfl rfl rfl (by
          have pos := (($wf).abi.pending guards.2.1).2.2.1
          simp; omega) rfl rfl rfl rfl rfl
      | exact ($wf).abi.start guards.1 guards.2.1 rfl guards.2.2.2.1 (by simp) rfl rfl ($wf).abi.lengths
    · first
      | exact ($wf).output.keep rfl rfl rfl rfl (.inl id) (fun _ => id)
      | exact ($wf).output.keep rfl rfl rfl rfl
          (.inl (by
            have finished := guards.1
            intro l
            cases finished.symm.trans l)) (fun _ => id)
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
        simp [allocate_utxo, Slots.length, Slots.replaceAt] at size ⊢
        omega))

private theorem bodyAllowed {s : SpecState} {op} (allowed : Allowed s op)
    (which : op = .EnterConstructor ∨ op = .EnterCall ∨ op = .YieldBegin ∨ op = .RegisterMethod) :
    s.curr_cid_phase ≠ .EffectHandlerExecuting := by
  intro eq
  rcases which with rfl | rfl | rfl | rfl <;>
    simp [Allowed, guest_allowed, is_token, eq] at allowed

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


set_option maxHeartbeats 4000000 in
/-- Every successful event of the executable specification preserves well-formedness. -/
theorem WellFormed.step {s t : SpecState} {e : Event} (wf : WellFormed s)
    (h : Starstream.step s e = some t) : WellFormed t := by
  cases e <;> evalStep at h
  case AssertSignedBy => obtain ⟨_, _, rfl⟩ := h; exact wf
  case HasMethod => obtain ⟨_, _, _, _, _, rfl⟩ := h; exact wf
  case PushEffectHandlerFrame => obtain ⟨allowed, _, rfl⟩ := h; exact wf.push _ allowed
  case RaiseEffect => obtain ⟨allowed, _, rfl⟩ := h; exact wf.raise _ _ allowed
  case AddEffectHandler effect =>
    obtain ⟨allowed, _, rest⟩ := h
    rw [bind_some] at rest
    obtain ⟨i, head, rest⟩ := rest
    simp only [lookup_bind, pure_some] at rest
    obtain ⟨_, rfl⟩ := rest
    exact wf.add i effect allowed head
  case PopEffectHandlerFrame =>
    obtain ⟨allowed, positive, rest⟩ := h
    rw [bind_some] at rest
    obtain ⟨i, head, rest⟩ := rest
    simp only [lookup_bind, pure_some] at rest
    obtain ⟨_, rfl⟩ := rest
    exact wf.pop i allowed positive head
  case SkipEffectHandler =>
    obtain ⟨allowed, _, _, rest⟩ := h
    simp only [bind_some, pure_some] at rest
    obtain ⟨_, _, i, head, scope, lookup, _, _, rfl⟩ := rest
    obtain ⟨_, rfl⟩ := (lookup_some ..).mp lookup
    exact wf.skip i allowed head
  case EnterEffectHandler id effect args =>
    obtain ⟨allowed, _, _, kind, _, _, rest⟩ := h
    rw [bind_some] at rest
    obtain ⟨i, head, rest⟩ := rest
    simp only [lookup_bind, guard_bind, pure_some] at rest
    obtain ⟨_, _, _, rfl⟩ := rest
    exact wf.enter i id effect args allowed kind head
  case ExitEffectHandler result =>
    obtain ⟨allowed, ne, _, _, _, rfl⟩ := h
    have ok := wf.exit result allowed
    unfold afterExit at ok
    simp only [Slots.replaceAt, Slots.length, show ((s.call_stack.length : Int) - 1).toNat =
      s.call_stack.length - 1 by omega, setLast ne, ← List.dropLast_eq_take] at ok
    exact ok
  case ResumeEffect result =>
    obtain ⟨allowed, _, _, kind, _, rfl⟩ := h
    simpa only [afterResume, Slots.pop, List.dropLast_eq_take] using wf.resume result allowed kind
  case ReceiveCallResult result =>
    obtain ⟨allowed, _, _, _, caller, _, rfl⟩ := h
    simpa only [afterReceive, afterReceiving, Slots.pop, List.dropLast_eq_take, caller] using wf.receive result allowed caller
  case Return result =>
    obtain ⟨allowed, valid, ne, frame, balanced, rest⟩ := h
    have success : Starstream.step s (.Return result) = some t := by
      evalStep
      exact ⟨allowed, valid, ne, frame, balanced, rest⟩
    obtain ⟨_, _, _, _, _, _, rfl⟩ := (returnResult ne).mp success
    exact wf.return result allowed frame balanced
  case SetStorage => unchanged wf h
  case SetTokenStorage => unchanged wf h
  case PreloadMethod => unchanged wf h
  case Upcast => unchanged wf h
  case GetStorage => unchanged wf h
  case GetTokenStorage =>
    split at h <;> simp only [guard_bind, pure_some, reduceCtorEq, and_false] at h
    unchanged wf h
  case ReadAbi => unchanged wf h
  case SkipConsumed => unchanged wf h
  case FinalizeCoordinator => unchanged wf h
  case FinishTransaction => unchanged wf h
  case BeginExecution =>
    obtain ⟨loading, _, abi, _, checked, rest⟩ := h
    have loaded := entryLoaded.mp checked
    have resting : Resting s.curr_cid_phase := by
      rw [(wf.loading loading).1]; refine ⟨?_, ?_, ?_, ?_⟩ <;> exact fun h => nomatch h
    have entered : Entered s.curr_cid_phase := by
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
  case CallCoordinator script arguments args =>
    obtain ⟨allowed, _, valid, _, rest⟩ := h
    rw [bind_some] at rest
    obtain ⟨ids, success, rest⟩ := rest
    rw [pure_some] at rest
    obtain ⟨held, rfl⟩ := forwarded.mp success
    have resting := restingAllowed (Or.inr (Or.inl rfl)) allowed
    have run := started allowed
    have entered := enteredAllowed (Or.inr (Or.inl rfl)) allowed
    have bound : ∀ arg ∈ args, arg.kind ≠ 0 → handleKey s arg.handle ∈ s.resource_resolver ∧
        ∀ j, resolved s arg.handle ≠ .Coord j := by
      intro arg mem nonzero
      obtain ⟨member, tag⟩ := held arg mem nonzero
      refine ⟨member, fun j eq => ?_⟩
      rw [eq] at tag
      change -1 = _ at tag
      obtain ⟨i, hit⟩ := List.getElem?_of_mem mem
      have checked := List.all_eq_true.mp (Bool.and_eq_true_iff.mp valid).2 (arg,i) (List.mk_mem_zipIdx_iff_getElem?.mpr hit)
      simp only [Bool.and_eq_true, decide_eq_true_eq] at checked
      have lo : 0 ≤ arg.kind := checked.1.1.1.2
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
      refine wf.types.push entered.1 (.inl rfl) rfl rfl
        ?_ rfl (fun _ m => m) (Or.inl .coord)
      have forwarded := wf.types.bindings.forward args (·.kind) (fun a => handleKey s a.handle) bound
      rw [appendMap, List.nil_append] at forwarded
      exact forwarded
  case NewUtxo =>
    obtain ⟨allowed, rest⟩ := h
    have resting := restingAllowed (Or.inl rfl) allowed
    have run := started allowed
    have entered := enteredAllowed (Or.inl rfl) allowed
    · called wf rest resting entered
      case abi => exact wf.abi.idle (.inr (notRoot allowed)) rfl rfl (wf.abi.lengths.put rfl)
      case output =>
        exact fun active move => wf.output.allocate rfl rfl rfl rfl
          (.inl run) move (.inr ⟨active, .inl ⟨rfl, by change Resting .CtorEnterPending; simp [Resting], fun h => nomatch h⟩⟩)
      case lifecycle => exact wf.lifecycle.allocate rfl rfl id
      case callee =>
        intro _ _
        refine ⟨?_, Table.get_put_self ..⟩
        intro mem
        have allocated := (wf.types.ready entered.1 _ mem).utxo s.next_utxo_id rfl
        obtain ⟨i, eq, lt⟩ := (wf.targets _ allocated).1
        change CoroutineId.Utxo s.next_utxo_id = .Utxo i at eq
        cases eq
        exact (Int.lt_irrefl _ lt)
      case entry => exact fun h => nomatch h
      case live => exact fun h => nomatch h
      case registered => exact fun _ _ => Std.ExtHashMap.mem_insert_self
      case types =>
        exact wf.types.push entered.1 (.inl rfl) rfl rfl wf.types.arguments rfl
          (fun _ m => putKeeps m) (Or.inl (.ofUtxo rfl Std.ExtHashMap.mem_insert_self))
      case started => exact run
  case Mint =>
    obtain ⟨allowed, rest⟩ := h
    have resting := restingAllowed (Or.inl rfl) allowed
    have run := started allowed
    have entered := enteredAllowed (Or.inl rfl) allowed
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
  case EnterMint =>
    obtain ⟨allowed, rest⟩ := h
    have resting := restingAllowed (Or.inr (Or.inr (Or.inr (Or.inl rfl)))) allowed
    have run := started allowed
    moved wf rest resting run allowed
    case types => exact wf.types.initType rfl (wf.types.finishMint _) (fun _ => rfl) rfl rfl rfl rfl
  case EnterConstructor =>
    obtain ⟨allowed, rest⟩ := h
    have resting := restingAllowed (Or.inr (Or.inr (Or.inr (Or.inl rfl)))) allowed
    have run := started allowed
    have utxo := rest.1
    moved wf rest resting run allowed
    case types => exact wf.types.move (Or.inr utxo) rfl rfl wf.types.bindings wf.types.arguments rfl (fun _ m => m)
  case YieldBegin =>
    obtain ⟨allowed, rest⟩ := h
    have resting := restingAllowed (Or.inr (Or.inr (Or.inr (Or.inr (Or.inr (Or.inl rfl)))))) allowed
    have run := started allowed
    have utxo := rest.2.1
    moved wf rest resting run allowed
    case types => exact wf.types.move (Or.inr utxo) rfl rfl wf.types.bindings wf.types.arguments rfl (fun _ m => putKeeps m)
  case RegisterMethod =>
    obtain ⟨allowed, rest⟩ := h
    have resting := restingAllowed (Or.inr (Or.inr (Or.inr (Or.inr (Or.inr (Or.inr rfl)))))) allowed
    have run := started allowed
    have utxo := rest.1
    moved wf rest resting run allowed
    case types => exact wf.types.move (Or.inr utxo) rfl rfl wf.types.bindings wf.types.arguments rfl (fun _ m => putKeeps m)
  case EnterAttach =>
    obtain ⟨allowed, rest⟩ := h
    have resting := restingAllowed (Or.inr (Or.inr (Or.inr (Or.inr (Or.inl rfl))))) allowed
    have run := started allowed
    have pending : s.curr_cid_phase = .CallEnterPending := by
      simp [guest_allowed, is_token] at allowed
      exact allowed.2
    have empty := Or.resolve_right wf.pending (by
      rintro ⟨_, i, eq⟩
      have token : is_token s.curr = true := rest.1
      rw [eq] at token
      contradiction)
    have owner : is_utxo (Table.get s.token_owners s.curr) = true ∧
        Table.get s.token_owners s.curr ∈ s.enabled_methods := by
      have token : is_token s.curr = true := rest.1
      cases hc : s.curr <;> rw [hc] at token <;> try contradiction
      rw [← hc]; exact (wf.attachment pending _ hc).2.2
    moved wf rest resting run allowed
    case types =>
      exact wf.types.move (Or.inl (by rw [pending]; decide)) rfl rfl
        (wf.types.bindings.put (.ofUtxo owner.1 owner.2)) wf.types.arguments rfl (fun _ m => m)
  case EnterCall =>
    obtain ⟨allowed, rest⟩ := h
    have resting := restingAllowed (Or.inr (Or.inr (Or.inr (Or.inr (Or.inl rfl))))) allowed
    have run := started allowed
    obtain ⟨_, _, _, _, _, _, success⟩ := rest
    rw [bind_some] at success
    obtain ⟨bindings, ok, rest⟩ := success
    rw [pure_some] at rest
    moved wf rest resting run allowed
    case types =>
      refine wf.types.move (Or.inl (pastCtor (by decide) allowed)) rfl rfl
        (typedEnter wf.types ok) ?_ rfl (fun _ m => m)
      intro c mem
      change some c ∈ empty_pending_resources at mem
      simp [empty_pending_resources] at mem
  case ReceiveNewResourceHandle =>
    obtain ⟨allowed, _, _, _, caller, _, rfl⟩ := h
    obtain ⟨nonToken, nonempty, pending⟩ := receiverAllowed (Or.inr (Or.inr ⟨rfl, rfl⟩)) allowed
    simp only [List.dropLast_eq_take]
    exact wf.received nonempty (Or.inr pending) caller nonToken rfl rfl rfl rfl (popLast _)
      (popLast _) rfl rfl rfl (started (s := s) allowed) rfl rfl rfl wf.targets rfl rfl rfl rfl
      (wf.abi.idle (.inr (notRoot allowed)) rfl rfl wf.abi.lengths) (wf.types.bindings.put (wf.types.top (pastCtor (by decide) allowed)))
  case CallMethod =>
    obtain ⟨allowed, _, _, bound, registered, enabled, idle, _, rest⟩ := h
    have targetLive := rest.1
    have resting := restingAllowed (Or.inr (Or.inr (Or.inl rfl))) allowed
    have run := started allowed
    have entered := enteredAllowed (Or.inr (Or.inr (Or.inl rfl))) allowed
    obtain ⟨live, nonToken⟩ := methodTarget (wf.targets _ registered).1
    called wf rest resting entered
    case abi => exact wf.abi.idle (.inr (notRoot allowed)) rfl rfl wf.abi.lengths
    case output => exact fun _ move => wf.output.keep rfl rfl rfl rfl (.inl id) move
    case lifecycle => exact wf.lifecycle.keep rfl rfl id
    case callee => exact fun _ _ => ⟨idle, targetLive⟩
    case live => exact live
    case entry => exact fun _ i h => (nonToken i h).elim
    case registered => exact fun _ _ => registered
    case started => exact run
    case types => exact wf.types.push entered.1 (.inl rfl) rfl rfl wf.types.arguments rfl (fun _ m => m) (Or.inl (wf.types.bindings _ bound))
  case Attach =>
    obtain ⟨allowed, -, receiver, destination, token, owner, rest⟩ := h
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
      refine ⟨Std.ExtHashMap.mem_insert_self, (wf.types.bindings _ receiver).token i eq, ?_, ?_⟩
      · exact (congrArg is_utxo (Table.get_put_self _ _ _)).trans owner
      · have dest := wf.types.bindings _ destination
        exact Eq.mpr (congrArg (fun c => c ∈ s.enabled_methods)
          (Table.get_put_self _ _ _)) (dest.enabled owner)
    case live => exact tokenLive token
    case registered => exact fun i utxo => (tokenTarget token i utxo).elim
    case started => exact run
    case types => exact wf.types.push entered.1 (.inl rfl) rfl rfl wf.types.arguments rfl (fun _ m => m) (Or.inl (wf.types.bindings _ receiver))

/-- States reached by successful specification steps from a fresh transaction. -/
inductive Reachable : SpecState → Prop
  | fresh {s : SpecState} (start : Fresh s) : Reachable s
  | step {s t : SpecState} {e : Event} (before : Reachable s)
      (step : Starstream.step s e = some t) : Reachable t

theorem Reachable.wellFormed {s : SpecState} (reachable : Reachable s) : WellFormed s := by
  induction reachable with
  | fresh start => exact .initial start
  | step _ step wf => exact wf.step step

end TraceRefinement
