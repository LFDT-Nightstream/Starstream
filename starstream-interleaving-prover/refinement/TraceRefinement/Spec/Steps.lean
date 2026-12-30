import TraceRefinement.Spec.Binding
import TraceRefinement.Spec.Invariant
import TraceRefinement.Spec.MethodCall

open Starstream
namespace TraceRefinement

private theorem receiverPositive {s : SpecState} (wf : WellFormed s)
    (pending : s.curr_cid_phase = .CallResultPending ∨ s.curr_cid_phase = .NewResourceHandlePending)
    (nonempty : 0 < s.call_stack.length) : 0 < s.instance_stack.length := by
  have top := wf.instances.receiver pending _ (Option.mem_def.mpr (last_lookup nonempty))
  have count := callsBelow nonempty
  rw [ite_eq_right top, wf.instances.count] at count
  omega

theorem callCoordinatorStep (s : SpecState) (script : EventIdentity) (arguments : List Int)
    (resources : List ResourceArgument)
    (allowed : Allowed s .CallCoordinator) (valid : valid_value arguments = true)
    (shape : valid_resources resources = true)
    (coord : is_coord s.curr = true)
    (held : ∀ i ∈ Slots.indices resources, HeldArgument s (Slots.nth resources i)) :
    Starstream.step s (.CallCoordinator script arguments resources) = some (afterCallCoordinator s script arguments resources) := by
  evalStep
  refine ⟨allowed, valid, shape, coord, ?_⟩
  rw [bind_some]
  refine ⟨resources.map (forwardedId s), forwarded.mpr ⟨?_, rfl⟩, rfl⟩
  intro a ha
  obtain ⟨i, hit⟩ := List.getElem?_of_mem ha
  have bound := (List.getElem?_eq_some_iff.mp hit).1
  simpa [Slots.nth_eq, hit, show ¬(i : Int) < 0 by omega] using held i ((Slots.mem_indices ..).mpr ⟨by omega, by simpa [Slots.length]⟩)

theorem setStorageStep (s : SpecState) (storage : List Int)
    (loading : s.tx_phase = .Loading) (tokens : s.next_token_id = 0)
    (abi : lastInputHasAbi s = true) (valid : valid_value storage = true) :
    Starstream.step s (.SetStorage storage) = some (afterSetStorage s storage) := by
  evalStep; exact ⟨loading, tokens, abi, valid, rfl⟩

theorem setTokenStorageStep (s : SpecState) (storage : List Int) (tokenType : Int)
    (loading : s.tx_phase = .Loading) (valid : valid_value storage = true) :
    Starstream.step s (.SetTokenStorage storage tokenType) = some (afterSetTokenStorage s storage tokenType) := by
  evalStep
  refine ⟨loading, valid, ?_⟩
  by_cases h : CoroutineId.Token s.next_token_id ∈ s.token_owners
  · simp only [afterSetTokenStorage, h, Table.lookup h, ↓reduceIte, Option.map_some]
  · simp [afterSetTokenStorage, h]

theorem yieldBeginStep (s : SpecState) (allowed : Allowed s .YieldBegin)
    (balanced : s.effect_local_depth = 0) (utxo : is_utxo s.curr = true) :
    Starstream.step s (.YieldBegin) = some (afterYieldBegin s) := by
  evalStep; exact ⟨allowed, balanced, utxo, rfl⟩

theorem registerMethodStep (s : SpecState) (method : EventIdentity) (wf : WellFormed s)
    (allowed : Allowed s .RegisterMethod) (utxo : is_utxo s.curr = true)
    (room : Table.get s.abi_method_count s.curr < 255) :
    Starstream.step s (.RegisterMethod method) = some (afterRegisterMethod s method) := by
  have mem : s.curr ∈ s.enabled_methods := by
    cases h : s.curr <;> rw [h] at utxo <;> try contradiction
    rw [← h]; exact wf.enabled.curr _ h
  obtain ⟨count, methods⟩ := (wf.targets _ mem).2
  evalStep
  exact ⟨allowed, utxo, count, room, methods, mem, rfl⟩

theorem preloadMethodStep (s : SpecState) (method : EventIdentity) (wf : WellFormed s)
    (loading : s.tx_phase = .Loading) (tokens : s.next_token_id = 0)
    (positive : 0 < s.next_utxo_id)
    (room : Table.get s.abi_method_count (.Utxo (s.next_utxo_id - 1)) < 255) :
    Starstream.step s (.PreloadMethod method) = some (afterPreloadMethod s method) := by
  have mem := wf.allocatedUtxo (s.next_utxo_id - 1) (by omega) (by omega)
  obtain ⟨count, methods⟩ := (wf.targets _ mem).2
  have len := (wf.loading loading).2.1
  unfold Slots.length at len
  evalStep
  exact ⟨loading, tokens, positive, count, room, methods, mem, by omega, by omega, rfl⟩

theorem pushStep (s : SpecState) (id : Int) (allowed : Allowed s .PushEffectHandlerFrame)
    (range : is_u32 id = true) :
    Starstream.step s (.PushEffectHandlerFrame id) = some (afterPush s id) := by
  evalStep; exact ⟨allowed, range, rfl⟩

theorem addStep (s : SpecState) (i : Int) (effect : EventIdentity) (allowed : Allowed s .AddEffectHandler) (wf : WellFormed s)
    (positive : 0 < s.effect_local_depth) (head : s.effect_head = some i) :
    Starstream.step s (.AddEffectHandler effect) = some (afterAdd s i effect) := by
  evalStep
  exact ⟨allowed, positive, bind_some.mpr ⟨i, head, (lookup_bind ..).mpr ⟨wf.links.visible i head, rfl⟩⟩⟩

theorem raiseStep (s : SpecState) (effect : EventIdentity) (args : List Int) (allowed : Allowed s .RaiseEffect)
    (valid : valid_value args = true) :
    Starstream.step s (.RaiseEffect effect args) = some (afterRaise s effect args) := by
  evalStep; exact ⟨allowed, valid, rfl⟩

theorem constructorStep (s : SpecState) (minting : Bool) (ctor : EventIdentity) (args : List Int) (allowed : Allowed s .NewUtxo)
    (valid : valid_value args = true) (coord : is_coord s.curr = true) :
    Starstream.step s (constructorEvent minting ctor args) = some (afterConstructor s minting ctor args) := by
  cases minting <;> simp only [constructorEvent, Bool.false_eq_true, ↓reduceIte] <;> evalStep <;> exact ⟨allowed, valid, coord, rfl⟩

theorem enterConstructorStep (s : SpecState) (ctor : EventIdentity) (args : List Int)
    (allowed : Allowed s .EnterConstructor) (utxo : is_utxo s.curr = true)
    (valid : valid_value args = true)
    (kind : (Slots.last s.call_stack).kind = .ConstructorCall)
    (arguments : (Slots.last s.call_stack).expected_arguments = args)
    (identity : (Slots.last s.call_stack).expected_identity = some ctor) :
    Starstream.step s (.EnterConstructor ctor args) = some (afterEnterConstructor s ctor args) := by
  evalStep; exact ⟨allowed, utxo, valid, stackPositive allowed, kind, arguments, identity, rfl⟩

theorem enterMintStep (s : SpecState) (ctor : EventIdentity) (args : List Int) (tokenTypeId : Int)
    (allowed : Allowed s .EnterConstructor) {i : Int} (token : s.curr = .Token i)
    (valid : valid_value args = true)
    (kind : (Slots.last s.call_stack).kind = .ConstructorCall)
    (arguments : (Slots.last s.call_stack).expected_arguments = args)
    (identity : (Slots.last s.call_stack).expected_identity = some ctor) :
    Starstream.step s (.EnterMint ctor args tokenTypeId) = some (afterEnterMint s ctor args tokenTypeId) := by
  evalStep; exact ⟨allowed, by rw [token]; rfl, valid, stackPositive allowed, kind, arguments, identity, rfl⟩

theorem skipStep (s : SpecState) (i : Int) (effect : EventIdentity) (allowed : Allowed s .SkipEffectHandler) (wf : WellFormed s)
    (kind : (Slots.last s.call_stack).kind = .EffectCall)
    (identity : (Slots.last s.call_stack).expected_identity = some effect)
    (head : s.effect_head = some i) (absent : effect ∉ (Slots.nth s.effect_arena i).effects) :
    Starstream.step s (.SkipEffectHandler) = some (afterSkip s i) := by
  evalStep
  refine ⟨allowed, stackPositive allowed, kind, bind_some.mpr ⟨effect, identity, bind_some.mpr ⟨i, head, ?_⟩⟩⟩
  rw [lookup_bind]
  exact ⟨wf.links.visible _ head, (guard_bind ..).mpr ⟨absent, rfl⟩⟩

theorem enterStep (s : SpecState) (i id : Int) (effect : EventIdentity) (args : List Int) (wf : WellFormed s)
    (allowed : Allowed s .EnterEffectHandler) (valid : valid_value args = true)
    (kind : (Slots.last s.call_stack).kind = .EffectCall)
    (identity : (Slots.last s.call_stack).expected_identity = some effect)
    (arguments : (Slots.last s.call_stack).expected_arguments = args)
    (head : s.effect_head = some i) (member : effect ∈ (Slots.nth s.effect_arena i).effects)
    (frame : (Slots.nth s.effect_arena i).frame_id = id) :
    Starstream.step s (.EnterEffectHandler id effect args) = some (afterEnter s i id effect args) := by
  evalStep
  refine ⟨allowed, valid, stackPositive allowed, kind, arguments, identity, bind_some.mpr ⟨i, head, ?_⟩⟩
  simp only [lookup_bind, guard_bind]
  exact ⟨wf.links.visible _ head, member, frame, rfl⟩

theorem exitStep (s : SpecState) (result : List Int) (allowed : Allowed s .ExitEffectHandler)
    (valid : valid_value result = true)
    (kind : (Slots.last s.call_stack).kind = .EffectCall)
    (balanced : s.effect_local_depth = 0) :
    Starstream.step s (.ExitEffectHandler result) = some (afterExit s result) := by
  evalStep
  refine ⟨allowed, stackPositive allowed, valid, kind, balanced, ?_⟩
  have ne := stackPositive allowed
  simp only [afterExit, Slots.replaceAt, Slots.length, show ((s.call_stack.length : Int) - 1).toNat =
    s.call_stack.length - 1 by omega, setLast ne, List.dropLast_eq_take]

theorem resumeStep (s : SpecState) (result : List Int) (allowed : Allowed s .ResumeEffect)
    (valid : valid_value result = true)
    (kind : (Slots.last s.call_stack).kind = .EffectCall)
    (expected : (Slots.last s.call_stack).expected_result = result) :
    Starstream.step s (.ResumeEffect result) = some (afterResume s result) := by
  evalStep
  refine ⟨allowed, stackPositive allowed, valid, kind, expected, ?_⟩
  simp only [afterResume, Slots.pop, List.dropLast_eq_take]

theorem receiveStep (s : SpecState) (result : List Int) (allowed : Allowed s .ReceiveCallResult) (wf : WellFormed s)
    (valid : valid_value result = true)
    (caller : (Slots.last s.call_stack).caller = s.curr)
    (expected : (Slots.last s.call_stack).expected_result = result) :
    Starstream.step s (.ReceiveCallResult result) = some (afterReceive s result) := by
  evalStep
  have phase : s.curr_cid_phase = .CallResultPending := by
    simp [Allowed, guest_allowed] at allowed; exact allowed.2
  have pos := receiverPositive wf (by simp [phase]) (stackPositive allowed)
  refine ⟨allowed, stackPositive allowed, valid, expected, caller, by simpa [List.length_pos_iff] using pos, ?_⟩
  simp only [afterReceive, afterReceiving, Slots.pop, List.dropLast_eq_take, caller]

theorem attachStep (s : SpecState) (token destination : Int)
    (allowed : Allowed s .Attach) (coord : is_coord s.curr = true)
    (receiver : handleKey s token ∈ s.resource_resolver)
    (dest : handleKey s destination ∈ s.resource_resolver)
    {i j : Int} (target : resolved s token = .Token i) (owner : resolved s destination = .Utxo j)
    (detached : resolved s token ∉ s.token_owners) :
    Starstream.step s (.Attach token destination) = some (afterAttach s token destination) := by
  evalStep
  exact ⟨allowed, coord, receiver, dest, show is_token (resolved s token) = true by rw [target]; rfl,
    show is_utxo (resolved s destination) = true by rw [owner]; rfl, detached, rfl⟩

theorem enterAttachStep (s : SpecState) (destination tokenType : Int) (wf : WellFormed s)
    (allowed : Allowed s .EnterCall) {i : Int} (token : s.curr = .Token i)
    (typed : Table.get s.token_type_ids s.curr = tokenType)
    (fresh : handleKey s destination ∉ s.resource_resolver) :
    Starstream.step s (.EnterAttach destination tokenType) = some (afterEnterAttach s destination tokenType) := by
  have phase : s.curr_cid_phase = .CallEnterPending := by
    simp [Allowed, guest_allowed] at allowed; exact allowed.2
  obtain ⟨owner, ty, _⟩ := wf.attachment phase _ token
  evalStep
  exact ⟨allowed, by rw [token]; rfl, ty, typed, fresh, owner, rfl⟩

theorem upcastStep (s : SpecState) (source result : Int)
    (allowed : Allowed s .Upcast)
    (bound : handleKey s source ∈ s.resource_resolver)
    (fresh : handleKey s result ∉ s.resource_resolver) :
    Starstream.step s (.Upcast source result) = some (afterUpcast s source result) := by
  evalStep; exact ⟨allowed, bound, fresh, rfl⟩

theorem receiveHandleStep (s : SpecState) (handle : Int) (wf : WellFormed s)
    (allowed : Allowed s .ReceiveNewResourceHandle)
    (caller : (Slots.last s.call_stack).caller = s.curr)
    (fresh : handleKey s handle ∉ s.resource_resolver) :
    Starstream.step s (.ReceiveNewResourceHandle handle) = some (afterReceiveHandle s handle) := by
  evalStep
  have phase : s.curr_cid_phase = .NewResourceHandlePending := by
    simp [Allowed, guest_allowed] at allowed; exact allowed.2
  have pos := receiverPositive wf (by simp [phase]) (stackPositive allowed)
  refine ⟨allowed, stackPositive allowed, fresh, pos, caller, by simpa [List.length_pos_iff] using pos, ?_⟩
  simp only [afterReceiveHandle, afterReceiving, Slots.pop, List.dropLast_eq_take, handleKey]

theorem returnStep (s : SpecState) (result : List Int) (allowed : Allowed s .Return) (wf : WellFormed s)
    (valid : valid_value result = true)
    (kind : (Slots.last s.call_stack).kind = .ProgramCall ∨
      (Slots.last s.call_stack).kind = .ConstructorCall)
    (balanced : s.effect_local_depth = 0)
    (unit : (Slots.last s.call_stack).kind = .ConstructorCall ∨ (∃ i, s.curr = .Token i) →
      (Slots.last s.call_stack).expected_result = result) :
    Starstream.step s (.Return result) = some (afterReturn s result) := by
  rw [returnResult (stackPositive allowed)]
  refine ⟨allowed, valid, kind, balanced, fun cond => unit (cond.imp_right ?_), ?_, rfl⟩
  · cases s.curr <;> simp [is_token]
  · intro h
    cases eq : s.curr <;> rw [eq] at h <;> try contradiction
    rw [← eq]; exact wf.enabled.curr _ eq

theorem beginExecutionStep (s : SpecState) (script : EventIdentity) (arguments ids : List Int)
    (valid : valid_value arguments = true) (loading : s.tx_phase = .Loading)
    (abi : lastInputHasAbi s = true) (size : Slots.length ids = RESOURCE_SLOTS)
    (loaded : ∀ id ∈ ids, loadedEntry s id) :
    Starstream.step s (.BeginExecution script arguments ids) = some (afterBeginExecution s script arguments ids) := by
  evalStep
  exact ⟨loading, valid, abi, by unfold Slots.length at size; omega, entryLoaded.mpr loaded, rfl⟩

theorem callMethodStep (s : SpecState) (resource : Int) (method : EventIdentity) (arguments : List Int) (wf : WellFormed s)
    (allowed : Allowed s .CallMethod) (valid : valid_value arguments = true)
    (coord : is_coord s.curr = true)
    (bound : handleKey s resource ∈ s.resource_resolver)
    (enabled : method ∈ Table.get s.enabled_methods (resolved s resource))
    (idle : resolved s resource ∉ s.instance_stack)
    (live : Table.get s.utxo_lifecycle (resolved s resource) = .Live) :
    Starstream.step s (.CallMethod resource method arguments) = some (afterCallMethod s resource method arguments) := by
  evalStep
  exact ⟨allowed, valid, coord, bound, registeredOfMethod enabled, enabled, idle,
    (wf.lifecycle.callable enabled).1, live, rfl⟩

theorem enterCallStep (s : SpecState) (identity : EventIdentity) (arguments : List Int)
    (resources : List ResourceArgument) (allowed : Allowed s .EnterCall)
    (valid : valid_value arguments = true) (shape : valid_resources resources = true)
    (kind : (Slots.last s.call_stack).kind = .ProgramCall)
    (args : (Slots.last s.call_stack).expected_arguments = arguments)
    (name : (Slots.last s.call_stack).expected_identity = some identity)
    (pending : s.pending_resources.length = RESOURCE_SLOTS)
    (tags : ∀ i ∈ entrySlots, (Slots.nth resources i).kind = resource_argument_kind (entryId s i))
    (fresh : FreshHandles s.resource_resolver (entryKey s resources) (entryId s) entrySlots) :
    Starstream.step s (.EnterCall identity arguments resources) = some (afterEnterCall s identity arguments resources) := by
  evalStep
  have size := (Bool.and_eq_true_iff.mp shape).1
  refine ⟨allowed, shape, valid, stackPositive allowed, kind, args, name, ?_⟩
  rw [bind_some]
  exact ⟨_, bindSuccess s resources (by simpa using size) pending tags fresh, rfl⟩

end TraceRefinement
