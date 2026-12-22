import TraceRefinement.Spec.Scopes
import Mathlib.Data.List.Chain

/-! The call stack as a Lean list: the top frame, the frame update of a handler exit and the pop
of a resume, and how `SavedFrames` follows them. -/

open Starstream

namespace TraceRefinement

/-- Tokens open no effect scopes and handle no effects. So while a token has the turn, the
local depth is zero and no handler result is waiting for its resume. Part of `WellFormed`. -/
def TokenIdle (s : SpecState) : Prop :=
  ∀ i, s.curr = .Token i →
    s.effect_local_depth = 0 ∧ s.curr_cid_phase ≠ .EffectResumePending

theorem lastFrame {stack : List CallFrame} (nonempty : 0 < stack.length) :
    Slots.last stack = stack[stack.length - 1] := by
  have idx : ((stack.length : Int) - 1).toNat = stack.length - 1 := by omega
  simp [Slots.last, Slots.nth, Slots.length, idx, List.getD_eq_getElem?_getD,
    show ¬(stack.length : Int) - 1 < 0 by omega]
  rw [List.getElem?_eq_getElem (by omega)]; rfl

theorem lastFrame_mem {stack : List CallFrame} (nonempty : 0 < stack.length) : Slots.last stack ∈ stack := by
  rw [lastFrame nonempty]; exact List.getElem_mem _

/-- Handler exit rewrites the result of the top frame in place. -/
theorem stackAfterExit (s : SpecState) (result : List Int) :
    (afterExit s result).call_stack = s.call_stack.set (s.call_stack.length - 1)
      { Slots.last s.call_stack with expected_result := result } := by
  have idx : ((s.call_stack.length : Int) - 1).toNat = s.call_stack.length - 1 := by omega
  simp [afterExit, Slots.replaceAt, Slots.length, idx]

theorem lastAfterExit (s : SpecState) (result : List Int) (nonempty : 0 < s.call_stack.length) :
    Slots.last (afterExit s result).call_stack =
      { Slots.last s.call_stack with expected_result := result } := by
  rw [stackAfterExit, lastFrame (by simpa using nonempty)]
  simp

/-- Resume drops the top frame. -/
theorem stackAfterResume (s : SpecState) (result : List Int) :
    (afterResume s result).call_stack = s.call_stack.take (s.call_stack.length - 1) := by
  have idx : ((s.call_stack.length : Int) - 1).toNat = s.call_stack.length - 1 := by omega
  simp [afterResume, Slots.pop]

/-- A call result is received by dropping the top frame, like a resume. -/
theorem stackAfterReceive (s : SpecState) (result : List Int) :
    (afterReceive s result).call_stack = s.call_stack.take (s.call_stack.length - 1) := by
  have idx : ((s.call_stack.length : Int) - 1).toNat = s.call_stack.length - 1 := by omega
  simp [afterReceive, afterReceiving, Slots.pop]

theorem SavedFrames.resting {arena stack} (saved : SavedFrames arena stack) (nonempty : 0 < stack.length) :
    Resting (Slots.last stack).saved_phase :=
  (saved _ (lastFrame_mem nonempty)).1.1

theorem SavedFrames.entered {arena stack} (saved : SavedFrames arena stack) (nonempty : 0 < stack.length) :
    Entered (Slots.last stack).saved_phase :=
  (saved _ (lastFrame_mem nonempty)).1.2

theorem SavedFrames.top {arena stack} (saved : SavedFrames arena stack) (nonempty : 0 < stack.length) :
    SavedContext arena (Slots.last stack) :=
  (saved _ (lastFrame_mem nonempty)).2

theorem SavedFrames.result {arena stack} (saved : SavedFrames arena stack) (result : List Int) :
    SavedFrames arena (stack.set (stack.length - 1) { Slots.last stack with expected_result := result }) := by
  intro frame member
  rcases List.mem_or_eq_of_mem_set member with old | rfl
  · exact saved frame old
  · have nonempty : 0 < stack.length := by
      cases stack with
      | nil => simp at member
      | cons => simp
    obtain ⟨caller, head, scopes⟩ := saved.top nonempty
    exact ⟨⟨saved.resting nonempty, saved.entered nonempty⟩, caller, head, scopes⟩

theorem SavedFrames.pop {arena stack} (saved : SavedFrames arena stack) (n : Nat) :
    SavedFrames arena (stack.take n) :=
  fun frame member => saved frame (List.mem_of_mem_take member)

theorem lastOption {stack : List CallFrame} (nonempty : 0 < stack.length) :
    stack.getLast? = some (Slots.last stack) := by
  rw [List.getLast?_eq_getElem?, lastFrame nonempty, List.getElem?_eq_getElem (by omega)]

/-- A nonempty stack is the frames below its top, then the top. -/
theorem snoc {stack : List CallFrame} (nonempty : 0 < stack.length) :
    stack.take (stack.length - 1) ++ [Slots.last stack] = stack := by
  rw [← List.dropLast_eq_take]
  exact List.dropLast_append_getLast? _ (lastOption nonempty)

theorem setLast {stack : List CallFrame} (nonempty : 0 < stack.length) (frame : CallFrame) :
    stack.set (stack.length - 1) frame = stack.take (stack.length - 1) ++ [frame] := by
  obtain ⟨pre, top, rfl⟩ : ∃ pre top, stack = pre ++ [top] := ⟨_, _, (snoc nonempty).symm⟩
  simp

/-- A return leaves the frame for the caller to pop, holding the result. -/
theorem stackAfterReturn (s : SpecState) (result : List Int) :
    (afterReturn s result).call_stack = s.call_stack.set (s.call_stack.length - 1)
      { Slots.last s.call_stack with expected_result := result } := by
  have idx : ((s.call_stack.length : Int) - 1).toNat = s.call_stack.length - 1 := by omega
  simp [afterReturn, Slots.replaceAt, Slots.length, idx]

theorem lastAfterReturn (s : SpecState) (result : List Int) (nonempty : 0 < s.call_stack.length) :
    Slots.last (afterReturn s result).call_stack =
      { Slots.last s.call_stack with expected_result := result } := by
  rw [stackAfterReturn s result, lastFrame (by simpa using nonempty)]
  simp

/-- Each frame that is not an effect frame is the base of the context saved by the frame above
it: the callee opened that many scopes above the head it was called with. -/
def Linked (arena : List EffectScope) (stack : List CallFrame) : Prop :=
  stack.IsChain fun below above => below.kind ≠ .EffectCall →
    Above arena below.saved_effect_head above.saved_effect_head above.saved_effect_depth

theorem Linked.transport {a b : List EffectScope} {stack} (linked : Linked a stack)
    (same : ∀ (i : Nat) (node : EffectScope), a[i]? = some node → ∃ node' : EffectScope, b[i]? = some node' ∧ node'.parent = node.parent) :
    Linked b stack :=
  List.IsChain.imp (fun _ _ path kind => (path kind).transport same) linked

theorem Linked.pop {arena stack} (linked : Linked arena stack) (n : Nat) : Linked arena (stack.take n) :=
  List.IsChain.take linked n

theorem Linked.push {arena stack} (linked : Linked arena stack) (frame : CallFrame)
    (top : ∀ below ∈ stack.getLast?, below.kind ≠ .EffectCall →
      Above arena below.saved_effect_head frame.saved_effect_head frame.saved_effect_depth) :
    Linked arena (stack ++ [frame]) :=
  List.isChain_append.mpr ⟨linked, List.isChain_singleton _, fun below member above first => by
    rw [List.head?_cons, Option.mem_def, Option.some.injEq] at first
    exact first ▸ top below member⟩

/-- The frame under the top one is the base of what the top frame saved. -/
theorem Linked.below {arena stack} (linked : Linked arena stack) (nonempty : 0 < stack.length) :
    ∀ below ∈ (stack.take (stack.length - 1)).getLast?, below.kind ≠ .EffectCall →
      Above arena below.saved_effect_head (Slots.last stack).saved_effect_head
        (Slots.last stack).saved_effect_depth := by
  intro below member
  have chain := linked
  unfold Linked at chain
  rw [← snoc nonempty] at chain
  exact (List.isChain_append.mp chain).2.2 below member _ (by simp)

/-- Rewriting the top frame's result keeps the links. -/
theorem Linked.result {arena stack} (linked : Linked arena stack) (result : List Int) :
    Linked arena (stack.set (stack.length - 1) { Slots.last stack with expected_result := result }) := by
  by_cases nonempty : 0 < stack.length
  · rw [setLast nonempty]
    exact (linked.pop _).push _ (linked.below nonempty)
  · have empty : stack = [] := List.length_eq_zero_iff.mp (by omega)
    subst empty
    exact List.isChain_nil

/-- The effect context agrees with the call stack. While the callee of the top frame runs, the
head is as many scopes above the head the frame saved as the local depth says, unless the frame
is an effect frame, whose handler starts from the scope that handles it. Once the callee is
done, the context is the one the frame saved. Frames link the same way down the stack, and a
frame expects the unit result until its callee supplies one. -/
structure Anchored (s : SpecState) : Prop where
  linked : Linked s.effect_arena s.call_stack
  running : s.curr_cid_phase ≠ .EffectHandlerPending → ¬Returned s.curr_cid_phase →
    ∀ top ∈ s.call_stack.getLast?, top.kind ≠ .EffectCall →
      Above s.effect_arena top.saved_effect_head s.effect_head s.effect_local_depth
  returned : Returned s.curr_cid_phase → ∀ top ∈ s.call_stack.getLast?,
    s.effect_head = top.saved_effect_head ∧ s.effect_local_depth = top.saved_effect_depth
  below : ∀ frame ∈ s.call_stack.dropLast, frame.expected_result = UNIT_VALUE
  top : ¬Returned s.curr_cid_phase →
    ∀ frame ∈ s.call_stack.getLast?, frame.expected_result = UNIT_VALUE

/-- While no result is waiting, every frame still expects the unit result. -/
theorem Anchored.units {s : SpecState} (a : Anchored s) (running : ¬Returned s.curr_cid_phase) :
    ∀ frame ∈ s.call_stack, frame.expected_result = UNIT_VALUE := by
  intro frame member
  cases last : s.call_stack.getLast? with
  | none => rw [List.getLast?_eq_none_iff.mp last] at member; cases member
  | some top =>
    rw [← List.dropLast_append_getLast? top last] at member
    rcases List.mem_append.mp member with lower | same
    · exact a.below frame lower
    · rw [List.mem_singleton.mp same]; exact a.top running top last

/-- Popping the top frame, once the context is back to what the frame saved. -/
theorem Anchored.pop {s t : SpecState} (a : Anchored s) (nonempty : 0 < s.call_stack.length)
    (arena : t.effect_arena = s.effect_arena)
    (stack : t.call_stack = s.call_stack.take (s.call_stack.length - 1))
    (head : t.effect_head = (Slots.last s.call_stack).saved_effect_head)
    (depth : t.effect_local_depth = (Slots.last s.call_stack).saved_effect_depth)
    (running : ¬Returned t.curr_cid_phase) : Anchored t := by
  refine ⟨?_, ?_, fun r => (running r).elim, ?_, ?_⟩
  · rw [arena, stack]; exact a.linked.pop _
  · intro _ _ top member kind
    rw [arena, head, depth]
    rw [stack] at member
    exact a.linked.below nonempty top member kind
  · intro frame member
    rw [stack, List.dropLast_eq_take] at member
    exact a.below frame (by rw [List.dropLast_eq_take]; exact List.mem_of_mem_take member)
  · intro _ frame member
    rw [stack] at member
    exact a.below frame (by rw [List.dropLast_eq_take]; exact List.mem_of_getLast? member)

/-- The callee of the top frame hands back a result, and with it the context the frame saved. -/
theorem Anchored.finish {s t : SpecState} (a : Anchored s) (nonempty : 0 < s.call_stack.length)
    (result : List Int) (arena : t.effect_arena = s.effect_arena)
    (stack : t.call_stack = s.call_stack.set (s.call_stack.length - 1)
      { Slots.last s.call_stack with expected_result := result })
    (head : t.effect_head = (Slots.last s.call_stack).saved_effect_head)
    (depth : t.effect_local_depth = (Slots.last s.call_stack).saved_effect_depth)
    (returned : Returned t.curr_cid_phase) : Anchored t := by
  have top : t.call_stack.getLast? = some { Slots.last s.call_stack with expected_result := result } := by
    rw [stack, setLast nonempty, List.getLast?_concat]
  refine ⟨?_, fun _ r => (r returned).elim, ?_, ?_, fun r => (r returned).elim⟩
  · rw [arena, stack]; exact a.linked.result _
  · intro _ frame member
    obtain rfl := Option.some.inj (top.symm.trans (Option.mem_def.mp member))
    exact ⟨head, depth⟩
  · intro frame member
    rw [stack, setLast nonempty, List.dropLast_concat] at member
    exact a.below frame (by rw [List.dropLast_eq_take]; exact member)

/-- A UTXO lookup in the method table must succeed. -/
def Registered {ν : Type} (methods : Std.ExtHashMap CoroutineId ν) (c : CoroutineId) : Prop :=
  ∀ i, c = .Utxo i → c ∈ methods

/-- The method table only gains keys. -/
theorem putKeeps {ν : Type} {methods : Std.ExtHashMap CoroutineId ν} {c k : CoroutineId} {v : ν} (member : c ∈ methods) :
    c ∈ Std.ExtHashMap.insert methods k v :=
  Std.ExtHashMap.mem_insert.mpr (Or.inr member)

/-- A lookup that finds a method finds the key: the default for a missing key is the empty set. -/
theorem registeredOfMethod {methods : Std.ExtHashMap CoroutineId (Std.ExtHashSet EventIdentity)} {c : CoroutineId} {method : EventIdentity}
    (enabled : method ∈ Table.get methods c) : c ∈ methods := by
  by_contra absent
  rw [Table.get, Std.ExtHashMap.getD_eq_fallback absent] at enabled
  exact absurd enabled Std.ExtHashSet.not_mem_empty

theorem popLast {α : Type} (l : List α) : Slots.pop l = l.take (l.length - 1) := rfl

/-- Every coroutine that has or can get the turn is registered: the current one, the caller of
each frame, and the owner of each scope. A return looks up the current UTXO's enabled methods. -/
structure Enabled (s : SpecState) : Prop where
  curr : Registered s.enabled_methods s.curr
  callers : ∀ frame ∈ s.call_stack, Registered s.enabled_methods frame.caller
  owners : ∀ node ∈ s.effect_arena, Registered s.enabled_methods node.owner

theorem Enabled.move {s t : SpecState} (methods : t.enabled_methods = s.enabled_methods)
    (curr : Registered s.enabled_methods t.curr)
    (callers : ∀ frame ∈ t.call_stack, Registered s.enabled_methods frame.caller)
    (owners : ∀ node ∈ t.effect_arena, Registered s.enabled_methods node.owner) : Enabled t :=
  ⟨methods ▸ curr, methods ▸ callers, methods ▸ owners⟩

/-- Rewriting the top frame's result, or dropping frames, leaves only callers already there. -/
theorem Enabled.result {s : SpecState} (e : Enabled s) (result : List Int) :
    ∀ frame ∈ s.call_stack.set (s.call_stack.length - 1)
      { Slots.last s.call_stack with expected_result := result },
      Registered s.enabled_methods frame.caller := by
  intro frame member
  rcases List.mem_or_eq_of_mem_set member with old | rfl
  · exact e.callers frame old
  · have nonempty : 0 < s.call_stack.length := by
      cases h : s.call_stack with
      | nil => rw [h] at member; simp at member
      | cons => simp
    exact e.callers (Slots.last s.call_stack) (lastFrame_mem nonempty)

theorem Enabled.pop {s : SpecState} (e : Enabled s) (n : Nat) :
    ∀ frame ∈ s.call_stack.take n, Registered s.enabled_methods frame.caller :=
  fun frame member => e.callers frame (List.mem_of_mem_take member)

/-- Registering an effect keeps every scope's owner. -/
theorem addOwner (s : SpecState) (i : Nat) (effect : EventIdentity) (node : EffectScope)
    (member : node ∈ (afterAdd s i effect).effect_arena) :
    ∃ old ∈ s.effect_arena, node.owner = old.owner := by
  have size : (afterAdd s i effect).effect_arena.length = s.effect_arena.length := by
    simp [afterAdd, Slots.replaceAt]
  obtain ⟨k, lookup⟩ := List.getElem?_of_mem member
  by_cases same : k = i
  · subst k
    have lt : i < s.effect_arena.length := size ▸ (List.getElem?_eq_some_iff.mp lookup).choose
    have old : Slots.nth s.effect_arena (i : Int) = s.effect_arena[i] := by
      simp [Slots.nth, List.getD_eq_getElem?_getD, lt, show ¬(i : Int) < 0 by omega]
    have eq : node = { s.effect_arena[i] with
        effects := Std.ExtHashSet.insert s.effect_arena[i].effects effect } := by
      simpa [afterAdd, Slots.replaceAt, lt, old] using lookup.symm
    exact ⟨_, List.getElem_mem lt, by rw [eq]⟩
  · have unchanged : s.effect_arena[k]? = some node := by
      simpa [afterAdd, Slots.replaceAt, List.getElem?_set, same, Ne.symm same] using lookup
    exact ⟨node, List.mem_of_getElem? unchanged, rfl⟩

/-- The frames that came with a coroutine instance: every frame but the effect frames. -/
def calls (stack : List CallFrame) : Nat :=
  (stack.filter fun frame => decide (frame.kind ≠ .EffectCall)).length

theorem calls_snoc (pre : List CallFrame) (frame : CallFrame) :
    calls (pre ++ [frame]) = calls pre + if frame.kind = .EffectCall then 0 else 1 := by
  by_cases effect : frame.kind = .EffectCall <;> simp [calls, List.filter_append, effect]

theorem callsBelow {stack : List CallFrame} (nonempty : 0 < stack.length) :
    calls (stack.take (stack.length - 1)) + (if (Slots.last stack).kind = .EffectCall then 0 else 1) =
      calls stack := by
  conv_rhs => rw [← snoc nonempty]
  exact (calls_snoc _ _).symm

/-- The instance stack has exactly as many entries as there are program and constructor
frames. A pending call result or resource handle requires such a frame on top, so receiving
it can safely pop both stacks. -/
structure Instances (s : SpecState) : Prop where
  count : calls s.call_stack = s.instance_stack.length
  receiver : s.curr_cid_phase = .CallResultPending ∨ s.curr_cid_phase = .NewResourceHandlePending →
    ∀ top ∈ s.call_stack.getLast?, top.kind ≠ .EffectCall

theorem Instances.result {s t : SpecState} (i : Instances s) (nonempty : 0 < s.call_stack.length)
    (result : List Int)
    (stack : t.call_stack = s.call_stack.set (s.call_stack.length - 1)
      { Slots.last s.call_stack with expected_result := result })
    (instances : t.instance_stack = s.instance_stack)
    (receiver : t.curr_cid_phase = .CallResultPending ∨ t.curr_cid_phase = .NewResourceHandlePending →
      (Slots.last s.call_stack).kind ≠ .EffectCall) :
    Instances t := by
  refine ⟨?_, fun waiting top member => ?_⟩
  · rw [stack, setLast nonempty, calls_snoc, instances]
    exact (callsBelow nonempty).trans i.count
  · rw [stack, setLast nonempty, List.getLast?_concat] at member
    obtain rfl := Option.some.inj (Option.mem_def.mp member)
    exact receiver waiting

theorem Instances.pop {s t : SpecState} (nonempty : 0 < s.call_stack.length)
    (stack : t.call_stack = s.call_stack.take (s.call_stack.length - 1))
    (count : calls s.call_stack = t.instance_stack.length +
      if (Slots.last s.call_stack).kind = .EffectCall then 0 else 1)
    (phase : Resting t.curr_cid_phase) : Instances t := by
  refine ⟨?_, fun waiting => (waiting.elim phase.2.2.1 phase.2.2.2).elim⟩
  rw [stack]
  exact Nat.add_right_cancel ((callsBelow nonempty).trans count)

/-- Every enabled-method key is a UTXO below the allocator with a count and registration list. -/
def MethodTargets (methods : Std.ExtHashMap CoroutineId (Std.ExtHashSet EventIdentity))
    (counts : Std.ExtHashMap CoroutineId Int) (registrations : Std.ExtHashMap CoroutineId (List EventIdentity)) (next : Int) : Prop :=
  ∀ c, c ∈ methods → (∃ i, c = .Utxo i ∧ i < next) ∧ c ∈ counts ∧ c ∈ registrations

theorem MethodTargets.put {methods counts registrations next limit k v n xs}
    (targets : MethodTargets methods counts registrations next) (mono : next ≤ limit)
    (allocated : ∃ i, k = .Utxo i ∧ i < limit) :
    MethodTargets (Std.ExtHashMap.insert methods k v) (Std.ExtHashMap.insert counts k n)
      (Std.ExtHashMap.insert registrations k xs) limit := by
  intro c member
  rcases (Table.mem_put ..).mp member with same | old
  · subst c; exact ⟨allocated, Std.ExtHashMap.mem_insert_self, Std.ExtHashMap.mem_insert_self⟩
  · obtain ⟨⟨i, eq, lt⟩, count, regs⟩ := targets c old
    exact ⟨⟨i, eq, Int.lt_of_lt_of_le lt mono⟩, putKeeps count, putKeeps regs⟩

theorem MethodTargets.allocate {methods counts registrations next v n xs}
    (targets : MethodTargets methods counts registrations next) :
    MethodTargets (Std.ExtHashMap.insert methods (.Utxo next) v) (Std.ExtHashMap.insert counts (.Utxo next) n)
      (Std.ExtHashMap.insert registrations (.Utxo next) xs) (next + 1) :=
  targets.put (Int.le_add_one (Int.le_refl _)) ⟨_, rfl, by omega⟩

theorem MethodTargets.preload {methods counts registrations next v n xs}
    (targets : MethodTargets methods counts registrations next) :
    MethodTargets (Std.ExtHashMap.insert methods (.Utxo (next - 1)) v) (Std.ExtHashMap.insert counts (.Utxo (next - 1)) n)
      (Std.ExtHashMap.insert registrations (.Utxo (next - 1)) xs) next :=
  targets.put (Int.le_refl _) ⟨_, rfl, by omega⟩

/-- Together with `Enabled`, this supplies the three map entries used by `register_method`. -/
abbrev AbiInitialized (s : SpecState) :=
  MethodTargets s.enabled_methods s.abi_method_count s.abi_registrations s.next_utxo_id

/-- Both lookups in `enter_attach` are defined, and the destination is a UTXO. -/
def PendingAttachment (s : SpecState) : Prop :=
  s.curr_cid_phase = .CallEnterPending → ∀ i, s.curr = .Token i →
    s.curr ∈ s.token_owners ∧ s.curr ∈ s.token_type_ids ∧
    is_utxo (Table.get s.token_owners s.curr) = true ∧
    Table.get s.token_owners s.curr ∈ s.enabled_methods

/-- `Coord(0)` is the transaction context and runs no code. Coordinators are allocated from one,
so the context is never an instance. -/
structure ContextIdle (s : SpecState) : Prop where
  allocator : 1 ≤ s.next_coordinator_id
  instances : CoroutineId.Coord 0 ∉ s.instance_stack
  owners : ∀ n ∈ s.effect_arena, n.owner ≠ .Coord 0
  root : s.curr = .Coord 0 → s.curr_cid_phase ≠ .EffectHandlerPending ∧ Entered s.curr_cid_phase

theorem ContextIdle.same {s t : SpecState} (c : ContextIdle s)
    (allocator : t.next_coordinator_id = s.next_coordinator_id)
    (instances : t.instance_stack = s.instance_stack)
    (arena : t.effect_arena = s.effect_arena)
    (root : t.curr = .Coord 0 → t.curr_cid_phase ≠ .EffectHandlerPending ∧ Entered t.curr_cid_phase) :
    ContextIdle t :=
  ⟨allocator ▸ c.allocator, instances ▸ c.instances, arena ▸ c.owners, root⟩

end TraceRefinement
