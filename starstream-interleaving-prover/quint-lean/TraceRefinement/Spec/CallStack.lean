import TraceRefinement.Spec.Scopes
import Mathlib.Data.List.Chain

/-! The call stack as a Lean list: the top frame, the frame update of a handler exit and the pop
of a resume, and how `SavedFrames` follows them. -/

open lean_bridge

namespace TraceRefinement

/-- Tokens open no effect scopes and handle no effects. So while a token has the turn, the
local depth is zero and no handler result is waiting for its resume. Part of `WellFormed`. -/
def TokenIdle (s : SpecState) : Prop :=
  ∀ i, s.state.curr = .Token i →
    s.state.effect_local_depth = 0 ∧ s.state.curr_cid_phase ≠ .EffectResumePending

theorem lastFrame {stack : List CallFrame} (nonempty : 0 < stack.length) :
    «utils::last» stack = stack[stack.length - 1] := by
  have idx : ((stack.length : Int) - 1).toNat = stack.length - 1 := by omega
  simp [«utils::last», Quint.List.nth, Quint.List.length, idx, List.getD_eq_getElem?_getD,
    show ¬(stack.length : Int) - 1 < 0 by omega]
  rw [List.getElem?_eq_getElem (by omega)]; rfl

theorem lastFrame_mem {stack : List CallFrame} (nonempty : 0 < stack.length) : «utils::last» stack ∈ stack := by
  rw [lastFrame nonempty]; exact List.getElem_mem _

/-- Handler exit rewrites the result of the top frame in place. -/
theorem stackAfterExit (s : SpecState) (result : List Int) :
    (afterExit s result).state.call_stack = s.state.call_stack.set (s.state.call_stack.length - 1)
      { «utils::last» s.state.call_stack with expected_result := result } := by
  have idx : ((s.state.call_stack.length : Int) - 1).toNat = s.state.call_stack.length - 1 := by omega
  simp [afterExit, Quint.List.replaceAt, Quint.List.length, idx]

theorem lastAfterExit (s : SpecState) (result : List Int) (nonempty : 0 < s.state.call_stack.length) :
    «utils::last» (afterExit s result).state.call_stack =
      { «utils::last» s.state.call_stack with expected_result := result } := by
  rw [stackAfterExit, lastFrame (by simpa using nonempty)]
  simp

/-- Resume drops the top frame. -/
theorem stackAfterResume (s : SpecState) (result : List Int) :
    (afterResume s result).state.call_stack = s.state.call_stack.take (s.state.call_stack.length - 1) := by
  have idx : ((s.state.call_stack.length : Int) - 1).toNat = s.state.call_stack.length - 1 := by omega
  simp [afterResume, «utils::pop_last», Quint.List.slice, Quint.List.length, idx]

/-- A call result is received by dropping the top frame, like a resume. -/
theorem stackAfterReceive (s : SpecState) (result : List Int) :
    (afterReceive s result).state.call_stack = s.state.call_stack.take (s.state.call_stack.length - 1) := by
  have idx : ((s.state.call_stack.length : Int) - 1).toNat = s.state.call_stack.length - 1 := by omega
  simp [afterReceive, afterReceiving, «utils::pop_last», Quint.List.slice, Quint.List.length, idx]

theorem SavedFrames.resting {arena stack} (saved : SavedFrames arena stack) (nonempty : 0 < stack.length) :
    Resting («utils::last» stack).saved_phase :=
  (saved _ (lastFrame_mem nonempty)).1.1

theorem SavedFrames.entered {arena stack} (saved : SavedFrames arena stack) (nonempty : 0 < stack.length) :
    Entered («utils::last» stack).saved_phase :=
  (saved _ (lastFrame_mem nonempty)).1.2

theorem SavedFrames.top {arena stack} (saved : SavedFrames arena stack) (nonempty : 0 < stack.length) :
    SavedContext arena («utils::last» stack) :=
  (saved _ (lastFrame_mem nonempty)).2

theorem SavedFrames.result {arena stack} (saved : SavedFrames arena stack) (result : List Int) :
    SavedFrames arena (stack.set (stack.length - 1) { «utils::last» stack with expected_result := result }) := by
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
    stack.getLast? = some («utils::last» stack) := by
  rw [List.getLast?_eq_getElem?, lastFrame nonempty, List.getElem?_eq_getElem (by omega)]

/-- A nonempty stack is the frames below its top, then the top. -/
theorem snoc {stack : List CallFrame} (nonempty : 0 < stack.length) :
    stack.take (stack.length - 1) ++ [«utils::last» stack] = stack := by
  rw [← List.dropLast_eq_take]
  exact List.dropLast_append_getLast? _ (lastOption nonempty)

theorem setLast {stack : List CallFrame} (nonempty : 0 < stack.length) (frame : CallFrame) :
    stack.set (stack.length - 1) frame = stack.take (stack.length - 1) ++ [frame] := by
  obtain ⟨pre, top, rfl⟩ : ∃ pre top, stack = pre ++ [top] := ⟨_, _, (snoc nonempty).symm⟩
  simp

/-- A return leaves the frame for the caller to pop, holding the result. -/
theorem stackAfterReturn (s : SpecState) (result : List Int) :
    (afterReturn s result).state.call_stack = s.state.call_stack.set (s.state.call_stack.length - 1)
      { «utils::last» s.state.call_stack with expected_result := result } := by
  have idx : ((s.state.call_stack.length : Int) - 1).toNat = s.state.call_stack.length - 1 := by omega
  simp [afterReturn, Quint.List.replaceAt, Quint.List.length, idx]

theorem lastAfterReturn (s : SpecState) (result : List Int) (nonempty : 0 < s.state.call_stack.length) :
    «utils::last» (afterReturn s result).state.call_stack =
      { «utils::last» s.state.call_stack with expected_result := result } := by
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
      Above arena below.saved_effect_head («utils::last» stack).saved_effect_head
        («utils::last» stack).saved_effect_depth := by
  intro below member
  have chain := linked
  unfold Linked at chain
  rw [← snoc nonempty] at chain
  exact (List.isChain_append.mp chain).2.2 below member _ (by simp)

/-- Rewriting the top frame's result keeps the links. -/
theorem Linked.result {arena stack} (linked : Linked arena stack) (result : List Int) :
    Linked arena (stack.set (stack.length - 1) { «utils::last» stack with expected_result := result }) := by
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
  linked : Linked s.state.effect_arena s.state.call_stack
  running : s.state.curr_cid_phase ≠ .EffectHandlerPending → ¬Returned s.state.curr_cid_phase →
    ∀ top ∈ s.state.call_stack.getLast?, top.kind ≠ .EffectCall →
      Above s.state.effect_arena top.saved_effect_head s.state.effect_head s.state.effect_local_depth
  returned : Returned s.state.curr_cid_phase → ∀ top ∈ s.state.call_stack.getLast?,
    s.state.effect_head = top.saved_effect_head ∧ s.state.effect_local_depth = top.saved_effect_depth
  below : ∀ frame ∈ s.state.call_stack.dropLast, frame.expected_result = «starstream::UNIT_VALUE»
  top : ¬Returned s.state.curr_cid_phase →
    ∀ frame ∈ s.state.call_stack.getLast?, frame.expected_result = «starstream::UNIT_VALUE»

/-- While no result is waiting, every frame still expects the unit result. -/
theorem Anchored.units {s : SpecState} (a : Anchored s) (running : ¬Returned s.state.curr_cid_phase) :
    ∀ frame ∈ s.state.call_stack, frame.expected_result = «starstream::UNIT_VALUE» := by
  intro frame member
  cases last : s.state.call_stack.getLast? with
  | none => rw [List.getLast?_eq_none_iff.mp last] at member; cases member
  | some top =>
    rw [← List.dropLast_append_getLast? top last] at member
    rcases List.mem_append.mp member with lower | same
    · exact a.below frame lower
    · rw [List.mem_singleton.mp same]; exact a.top running top last

/-- Popping the top frame, once the context is back to what the frame saved. -/
theorem Anchored.pop {s t : SpecState} (a : Anchored s) (nonempty : 0 < s.state.call_stack.length)
    (arena : t.state.effect_arena = s.state.effect_arena)
    (stack : t.state.call_stack = s.state.call_stack.take (s.state.call_stack.length - 1))
    (head : t.state.effect_head = («utils::last» s.state.call_stack).saved_effect_head)
    (depth : t.state.effect_local_depth = («utils::last» s.state.call_stack).saved_effect_depth)
    (running : ¬Returned t.state.curr_cid_phase) : Anchored t := by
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
theorem Anchored.finish {s t : SpecState} (a : Anchored s) (nonempty : 0 < s.state.call_stack.length)
    (result : List Int) (arena : t.state.effect_arena = s.state.effect_arena)
    (stack : t.state.call_stack = s.state.call_stack.set (s.state.call_stack.length - 1)
      { «utils::last» s.state.call_stack with expected_result := result })
    (head : t.state.effect_head = («utils::last» s.state.call_stack).saved_effect_head)
    (depth : t.state.effect_local_depth = («utils::last» s.state.call_stack).saved_effect_depth)
    (returned : Returned t.state.curr_cid_phase) : Anchored t := by
  have top : t.state.call_stack.getLast? = some { «utils::last» s.state.call_stack with expected_result := result } := by
    rw [stack, setLast nonempty, List.getLast?_concat]
  refine ⟨?_, fun _ r => (r returned).elim, ?_, ?_, fun r => (r returned).elim⟩
  · rw [arena, stack]; exact a.linked.result _
  · intro _ frame member
    obtain rfl := Option.some.inj (top.symm.trans (Option.mem_def.mp member))
    exact ⟨head, depth⟩
  · intro frame member
    rw [stack, setLast nonempty, List.dropLast_concat] at member
    exact a.below frame (by rw [List.dropLast_eq_take]; exact member)

/-- A UTXO has an entry in the method table. Quint's `get` fails on a missing key where the Lean
embedding returns a default, so a lookup at a UTXO needs this to mean the same on both sides. -/
def Registered {ν : Type} (methods : Quint.Map CoroutineId ν) (c : CoroutineId) : Prop :=
  ∀ i, c = .Utxo i → c ∈ methods

/-- The method table only gains keys. -/
theorem putKeeps {ν : Type} {methods : Quint.Map CoroutineId ν} {c k : CoroutineId} {v : ν} (member : c ∈ methods) :
    c ∈ Quint.Map.put methods k v :=
  Std.ExtTreeMap.mem_insert.mpr (Or.inr member)

/-- A lookup that finds a method finds the key: the default for a missing key is the empty set. -/
theorem registeredOfMethod {methods : Quint.Map CoroutineId (Quint.Set String)} {c : CoroutineId} {method : String}
    (enabled : method ∈ Quint.Map.get methods c) : c ∈ methods := by
  by_contra absent
  rw [Quint.Map.get, Std.ExtTreeMap.getD_eq_fallback absent] at enabled
  exact absurd enabled Std.ExtTreeSet.not_mem_empty

theorem inInstanceSet (c : CoroutineId) (stack : List CoroutineId) :
    c ∈ «utils::to_set» stack ↔ c ∈ stack := by
  have aux (xs : List CoroutineId) (acc : Quint.Set CoroutineId) :
      c ∈ xs.foldl (fun a x => Quint.Set.union a (Quint.Set.ofList [x])) acc ↔
        c ∈ acc ∨ c ∈ xs := by
    induction xs generalizing acc with
    | nil => simp
    | cons x xs ih => simp [ih, or_assoc]
  simp [«utils::to_set», Quint.List.foldl, aux]

theorem popLast {α : Type} [Ord α] [Std.TransOrd α] [Std.LawfulEqOrd α] [DecidableEq α] [Hashable α] [Repr α]
    [Inhabited α] (l : List α) : «utils::pop_last» l = l.take (l.length - 1) := by
  have idx : ((l.length : Int) - 1).toNat = l.length - 1 := by omega
  simp [«utils::pop_last», Quint.List.slice, Quint.List.length, idx]

/-- Every coroutine that has or can get the turn is registered: the current one, the caller of
each frame, and the owner of each scope. A return looks up the current UTXO's enabled methods. -/
structure Enabled (s : SpecState) : Prop where
  curr : Registered s.state.enabled_methods s.state.curr
  callers : ∀ frame ∈ s.state.call_stack, Registered s.state.enabled_methods frame.caller
  owners : ∀ node ∈ s.state.effect_arena, Registered s.state.enabled_methods node.owner

theorem Enabled.move {s t : SpecState} (methods : t.state.enabled_methods = s.state.enabled_methods)
    (curr : Registered s.state.enabled_methods t.state.curr)
    (callers : ∀ frame ∈ t.state.call_stack, Registered s.state.enabled_methods frame.caller)
    (owners : ∀ node ∈ t.state.effect_arena, Registered s.state.enabled_methods node.owner) : Enabled t :=
  ⟨methods ▸ curr, methods ▸ callers, methods ▸ owners⟩

/-- Rewriting the top frame's result, or dropping frames, leaves only callers already there. -/
theorem Enabled.result {s : SpecState} (e : Enabled s) (result : List Int) :
    ∀ frame ∈ s.state.call_stack.set (s.state.call_stack.length - 1)
      { «utils::last» s.state.call_stack with expected_result := result },
      Registered s.state.enabled_methods frame.caller := by
  intro frame member
  rcases List.mem_or_eq_of_mem_set member with old | rfl
  · exact e.callers frame old
  · have nonempty : 0 < s.state.call_stack.length := by
      cases h : s.state.call_stack with
      | nil => rw [h] at member; simp at member
      | cons => simp
    exact e.callers («utils::last» s.state.call_stack) (lastFrame_mem nonempty)

theorem Enabled.pop {s : SpecState} (e : Enabled s) (n : Nat) :
    ∀ frame ∈ s.state.call_stack.take n, Registered s.state.enabled_methods frame.caller :=
  fun frame member => e.callers frame (List.mem_of_mem_take member)

/-- Registering an effect keeps every scope's owner. -/
theorem addOwner (s : SpecState) (i : Nat) (effect : String) (node : EffectScope)
    (member : node ∈ (afterAdd s i effect).state.effect_arena) :
    ∃ old ∈ s.state.effect_arena, node.owner = old.owner := by
  have size : (afterAdd s i effect).state.effect_arena.length = s.state.effect_arena.length := by
    simp [afterAdd, Quint.List.replaceAt]
  obtain ⟨k, lookup⟩ := List.getElem?_of_mem member
  by_cases same : k = i
  · subst k
    have lt : i < s.state.effect_arena.length := size ▸ (List.getElem?_eq_some_iff.mp lookup).choose
    have old : Quint.List.nth s.state.effect_arena (i : Int) = s.state.effect_arena[i] := by
      simp [Quint.List.nth, List.getD_eq_getElem?_getD, lt, show ¬(i : Int) < 0 by omega]
    have eq : node = { s.state.effect_arena[i] with
        effects := «utils::insert» s.state.effect_arena[i].effects effect } := by
      simpa [afterAdd, Quint.List.replaceAt, lt, old] using lookup.symm
    exact ⟨_, List.getElem_mem lt, by rw [eq]⟩
  · have unchanged : s.state.effect_arena[k]? = some node := by
      simpa [afterAdd, Quint.List.replaceAt, List.getElem?_set, same, Ne.symm same] using lookup
    exact ⟨node, List.mem_of_getElem? unchanged, rfl⟩

/-- The frames that came with a coroutine instance: every frame but the effect frames. -/
def calls (stack : List CallFrame) : Nat :=
  (stack.filter fun frame => decide (frame.kind ≠ .EffectCall)).length

theorem calls_snoc (pre : List CallFrame) (frame : CallFrame) :
    calls (pre ++ [frame]) = calls pre + if frame.kind = .EffectCall then 0 else 1 := by
  by_cases effect : frame.kind = .EffectCall <;> simp [calls, List.filter_append, effect]

theorem callsBelow {stack : List CallFrame} (nonempty : 0 < stack.length) :
    calls (stack.take (stack.length - 1)) + (if («utils::last» stack).kind = .EffectCall then 0 else 1) =
      calls stack := by
  conv_rhs => rw [← snoc nonempty]
  exact (calls_snoc _ _).symm

/-- The instance stack has exactly as many entries as there are program and constructor
frames. A pending call result or resource handle requires such a frame on top, so receiving
it can safely pop both stacks. -/
structure Instances (s : SpecState) : Prop where
  count : calls s.state.call_stack = s.state.instance_stack.length
  receiver : s.state.curr_cid_phase = .CallResultPending ∨ s.state.curr_cid_phase = .NewResourceHandlePending →
    ∀ top ∈ s.state.call_stack.getLast?, top.kind ≠ .EffectCall

theorem Instances.result {s t : SpecState} (i : Instances s) (nonempty : 0 < s.state.call_stack.length)
    (result : List Int)
    (stack : t.state.call_stack = s.state.call_stack.set (s.state.call_stack.length - 1)
      { «utils::last» s.state.call_stack with expected_result := result })
    (instances : t.state.instance_stack = s.state.instance_stack)
    (receiver : t.state.curr_cid_phase = .CallResultPending ∨ t.state.curr_cid_phase = .NewResourceHandlePending →
      («utils::last» s.state.call_stack).kind ≠ .EffectCall) :
    Instances t := by
  refine ⟨?_, fun waiting top member => ?_⟩
  · rw [stack, setLast nonempty, calls_snoc, instances]
    exact (callsBelow nonempty).trans i.count
  · rw [stack, setLast nonempty, List.getLast?_concat] at member
    obtain rfl := Option.some.inj (Option.mem_def.mp member)
    exact receiver waiting

theorem Instances.pop {s t : SpecState} (nonempty : 0 < s.state.call_stack.length)
    (stack : t.state.call_stack = s.state.call_stack.take (s.state.call_stack.length - 1))
    (count : calls s.state.call_stack = t.state.instance_stack.length +
      if («utils::last» s.state.call_stack).kind = .EffectCall then 0 else 1)
    (phase : Resting t.state.curr_cid_phase) : Instances t := by
  refine ⟨?_, fun waiting => (waiting.elim phase.2.2.1 phase.2.2.2).elim⟩
  rw [stack]
  exact Nat.add_right_cancel ((callsBelow nonempty).trans count)

/-- Every enabled-method key is a UTXO below the allocator with a count and registration list. -/
def MethodTargets (methods : Quint.Map CoroutineId (Quint.Set String))
    (counts : Quint.Map CoroutineId Int) (registrations : Quint.Map CoroutineId (List String)) (next : Int) : Prop :=
  ∀ c, c ∈ methods → (∃ i, c = .Utxo i ∧ i < next) ∧ c ∈ counts ∧ c ∈ registrations

theorem MethodTargets.put {methods counts registrations next limit k v n xs}
    (targets : MethodTargets methods counts registrations next) (mono : next ≤ limit)
    (allocated : ∃ i, k = .Utxo i ∧ i < limit) :
    MethodTargets (Quint.Map.put methods k v) (Quint.Map.put counts k n)
      (Quint.Map.put registrations k xs) limit := by
  intro c member
  rcases (Quint.Map.mem_put ..).mp member with same | old
  · subst c; exact ⟨allocated, Std.ExtTreeMap.mem_insert_self, Std.ExtTreeMap.mem_insert_self⟩
  · obtain ⟨⟨i, eq, lt⟩, count, regs⟩ := targets c old
    exact ⟨⟨i, eq, Int.lt_of_lt_of_le lt mono⟩, putKeeps count, putKeeps regs⟩

theorem MethodTargets.allocate {methods counts registrations next v n xs}
    (targets : MethodTargets methods counts registrations next) :
    MethodTargets (Quint.Map.put methods (.Utxo next) v) (Quint.Map.put counts (.Utxo next) n)
      (Quint.Map.put registrations (.Utxo next) xs) (next + 1) :=
  targets.put (Int.le_add_one (Int.le_refl _)) ⟨_, rfl, by omega⟩

theorem MethodTargets.preload {methods counts registrations next v n xs}
    (targets : MethodTargets methods counts registrations next) :
    MethodTargets (Quint.Map.put methods (.Utxo (next - 1)) v) (Quint.Map.put counts (.Utxo (next - 1)) n)
      (Quint.Map.put registrations (.Utxo (next - 1)) xs) next :=
  targets.put (Int.le_refl _) ⟨_, rfl, by omega⟩

/-- Together with `Enabled`, this supplies the three map entries used by `register_method`. -/
abbrev AbiInitialized (s : SpecState) :=
  MethodTargets s.state.enabled_methods s.state.abi_method_count s.state.abi_registrations s.state.next_utxo_id

/-- Both lookups in `enter_attach` are defined, and the destination is a UTXO. -/
def PendingAttachment (s : SpecState) : Prop :=
  s.state.curr_cid_phase = .CallEnterPending → ∀ i, s.state.curr = .Token i →
    s.state.curr ∈ s.state.token_owners ∧ s.state.curr ∈ s.state.token_type_ids ∧
    «starstream::is_utxo» (Quint.Map.get s.state.token_owners s.state.curr) = true ∧
    Quint.Map.get s.state.token_owners s.state.curr ∈ s.state.enabled_methods

/-- `Coord(0)` is the transaction context and runs no code. Coordinators are allocated from one,
so the context is never an instance. -/
structure ContextIdle (s : SpecState) : Prop where
  allocator : 1 ≤ s.state.next_coordinator_id
  instances : CoroutineId.Coord 0 ∉ s.state.instance_stack
  owners : ∀ n ∈ s.state.effect_arena, n.owner ≠ .Coord 0
  root : s.state.curr = .Coord 0 → s.state.curr_cid_phase ≠ .EffectHandlerPending ∧ Entered s.state.curr_cid_phase

theorem ContextIdle.same {s t : SpecState} (c : ContextIdle s)
    (allocator : t.state.next_coordinator_id = s.state.next_coordinator_id)
    (instances : t.state.instance_stack = s.state.instance_stack)
    (arena : t.state.effect_arena = s.state.effect_arena)
    (root : t.state.curr = .Coord 0 → t.state.curr_cid_phase ≠ .EffectHandlerPending ∧ Entered t.state.curr_cid_phase) :
    ContextIdle t :=
  ⟨allocator ▸ c.allocator, instances ▸ c.instances, arena ▸ c.owners, root⟩

end TraceRefinement
