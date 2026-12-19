import Quint

quint_module "../../lean_bridge.json" (main := lean_bridge) (declared := false)
end lean_bridge

open lean_bridge

namespace TraceRefinement

abbrev SpecState := State (FieldAbstractType ∅)
abbrev Allowed (s : SpecState) (op : Opcode) :=
  action_allowed (χ := FieldAbstractType ∅) op (Theory.mk (events := ∅)) s = true

abbrev EventSet := Quint.Set lean_bridge.Event

abbrev BridgeStep (events : EventSet) := (relationalTransitionSystem events).tr ⟨⟩

/-- Start a fresh registration set for the current UTXO. -/
def afterYieldBegin (s : SpecState) : SpecState :=
  { last_event := .YieldBeginEvent, state := { s.state with
      curr_cid_phase := .Registering
      abi_method_count := Quint.Map.put s.state.abi_method_count s.state.curr 0
      abi_registrations := Quint.Map.put s.state.abi_registrations s.state.curr []
      enabled_methods := Quint.Map.put s.state.enabled_methods s.state.curr (Quint.Set.ofList []) } }

theorem yieldBeginStep {events : EventSet} (s : SpecState) (allowed : Allowed s .YieldBegin)
    (balanced : s.state.effect_local_depth = 0) (utxo : «starstream::is_utxo» s.state.curr = true)
    (available : lean_bridge.Event.YieldBeginEvent ∈ events) :
    BridgeStep events s .take_yield_begin (afterYieldBegin s) := by
  simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_yield_begin.ext.derived_eq,
    take_yield_begin.ext.tr]
  exact ⟨.YieldBeginEvent, available, rfl, allowed, balanced, utxo, rfl⟩

/-- The ABI preserves order and duplicates, while method dispatch uses a set. -/
def afterRegisterMethod (s : SpecState) (method : String) : SpecState :=
  { last_event := .RegisterMethodEvent method, state := { s.state with
      curr_cid_phase := .Registering
      abi_method_count := Quint.Map.setBy s.state.abi_method_count s.state.curr (· + 1)
      abi_registrations := Quint.Map.setBy s.state.abi_registrations s.state.curr (· ++ [method])
      enabled_methods := Quint.Map.setBy s.state.enabled_methods s.state.curr
        (fun prev => «utils::insert» prev method) } }

theorem registerMethodStep {events : EventSet} (s : SpecState) (method : String)
    (allowed : Allowed s .RegisterMethod) (utxo : «starstream::is_utxo» s.state.curr = true)
    (room : Quint.Map.get s.state.abi_method_count s.state.curr < 255)
    (available : lean_bridge.Event.RegisterMethodEvent method ∈ events) :
    BridgeStep events s .take_register_method (afterRegisterMethod s method) := by
  simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_register_method.ext.derived_eq,
    take_register_method.ext.tr]
  exact ⟨.RegisterMethodEvent method, available, rfl, allowed, utxo, room, rfl⟩

/-- Loading extends the last input's ABI without changing the coroutine phase. -/
def afterPreloadMethod (s : SpecState) (method : String) : SpecState :=
  let i := s.state.next_utxo_id - 1
  { last_event := .PreloadMethodEvent method, state := { s.state with
      abi_method_count := Quint.Map.setBy s.state.abi_method_count (.Utxo i) (· + 1)
      abi_registrations := Quint.Map.setBy s.state.abi_registrations (.Utxo i) (· ++ [method])
      tx_inputs := Quint.List.replaceAt s.state.tx_inputs i
        { «utils::last» s.state.tx_inputs with methods := («utils::last» s.state.tx_inputs).methods ++ [method] }
      enabled_methods := Quint.Map.setBy s.state.enabled_methods (.Utxo i)
        (fun prev => «utils::insert» prev method) } }

theorem preloadMethodStep {events : EventSet} (s : SpecState) (method : String)
    (loading : s.state.tx_phase = .Loading) (tokens : s.state.next_token_id = 0)
    (positive : 0 < s.state.next_utxo_id)
    (room : Quint.Map.get s.state.abi_method_count (.Utxo (s.state.next_utxo_id - 1)) < 255)
    (available : lean_bridge.Event.PreloadMethodEvent method ∈ events) :
    BridgeStep events s .take_preload_method (afterPreloadMethod s method) := by
  simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_preload_method.ext.derived_eq,
    take_preload_method.ext.tr]
  exact ⟨.PreloadMethodEvent method, available, rfl, loading, tokens, positive, room, rfl⟩

def afterPush (s : SpecState) (id : Int) : SpecState :=
  { last_event := .PushEffectHandlerFrameEvent id, state := { s.state with
      effect_arena := s.state.effect_arena ++ [{
        parent := s.state.effect_head, owner := s.state.curr, frame_id := id, effects := Quint.Set.ofList [] }]
      effect_head := some (Quint.List.length s.state.effect_arena)
      effect_local_depth := s.state.effect_local_depth + 1 } }

theorem pushStep {events : EventSet} (s : SpecState) (id : Int) (allowed : Allowed s .PushEffectHandlerFrame)
    (range : «starstream::is_u32» id = true)
    (available : (.PushEffectHandlerFrameEvent id : lean_bridge.Event) ∈ events) :
    BridgeStep events s .take_push_effect_handler_frame (afterPush s id) := by
  simp only [BridgeStep, relationalTransitionSystem, Next, NextAct,
    take_push_effect_handler_frame.ext.derived_eq, take_push_effect_handler_frame.ext.tr]
  refine ⟨.PushEffectHandlerFrameEvent id, available, rfl, ?_⟩
  exact ⟨allowed, range, rfl⟩

def afterAdd (s : SpecState) (i : Int) (effect : String) : SpecState :=
  let scope := Quint.List.nth s.state.effect_arena i
  { last_event := .AddEffectHandlerEvent effect, state := { s.state with
    effect_arena := Quint.List.replaceAt s.state.effect_arena i
      { scope with effects := «utils::insert» scope.effects effect } } }

local macro "reduceFields" : tactic =>
  `(tactic| dsimp +instances only [FieldRepresentation.get, FieldRepresentation.setSingle, getFrom,
    setIn, id, CanonicalField.set, IteratedArrow.curry, IteratedArrow.uncurry,
    FieldUpdatePat.match, IteratedProd.patCmp, Option.elim, ↓reduceIte])

theorem addStep {events : EventSet} (s : SpecState) (i : Int) (effect : String) (allowed : Allowed s .AddEffectHandler)
    (positive : 0 < s.state.effect_local_depth) (head : s.state.effect_head = some i)
    (available : (.AddEffectHandlerEvent effect : lean_bridge.Event) ∈ events) :
    BridgeStep events s .take_add_effect_handler_5 (afterAdd s i effect) := by
  simp only [BridgeStep, relationalTransitionSystem, Next, NextAct,
    take_add_effect_handler_5.ext.derived_eq, take_add_effect_handler_5.ext.tr]
  refine ⟨.AddEffectHandlerEvent effect, available, rfl, ?_⟩
  refine ⟨allowed, positive, ?_, ?_⟩ <;> reduceFields <;> simp [afterAdd, head]

def afterPopScope (s : SpecState) (i : Int) : SpecState :=
  { last_event := .PopEffectHandlerFrameEvent, state := { s.state with
      effect_head := (Quint.List.nth s.state.effect_arena i).parent
      effect_local_depth := s.state.effect_local_depth - 1 } }

def afterRaise (s : SpecState) (effect : String) (args : List Int) : SpecState :=
  { last_event := .RaiseEffectEvent { effect := effect, arguments := args }, state := { s.state with
      call_stack := s.state.call_stack ++ [{
        kind := .EffectCall, caller := s.state.curr,
        expected_arguments := args, expected_result := «starstream::UNIT_VALUE», expected_identity := some effect,
        saved_phase := s.state.curr_cid_phase, saved_effect_head := s.state.effect_head,
        saved_effect_depth := s.state.effect_local_depth }]
      curr_cid_phase := .EffectHandlerPending } }

theorem raiseStep {events : EventSet} (s : SpecState) (effect : String) (args : List Int) (allowed : Allowed s .RaiseEffect)
    (valid : «starstream::valid_value» args = true)
    (available : (.RaiseEffectEvent { effect := effect, arguments := args } : lean_bridge.Event) ∈ events) :
    BridgeStep events s .take_raise_effect (afterRaise s effect args) := by
  simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_raise_effect.ext.derived_eq, take_raise_effect.ext.tr]
  refine ⟨.RaiseEffectEvent { effect := effect, arguments := args }, available, rfl, ?_⟩
  exact ⟨allowed, valid, rfl⟩

def constructorTarget (s : SpecState) (minting : Bool) : CoroutineId :=
  if minting then .Token s.state.next_token_id else .Utxo s.state.next_utxo_id

/-- Both forms of `call_constructor` allocate an instance and push a constructor frame.
Only a UTXO gets lifecycle and method-registration entries. -/
def afterConstructor (s : SpecState) (minting : Bool) (ctor : String) (args : List Int) : SpecState :=
  let target := constructorTarget s minting
  { last_event := .CallConstructorEvent { minting, constructor := ctor, arguments := args },
    state := { s.state with
      next_token_id := if minting then s.state.next_token_id + 1 else s.state.next_token_id
      next_utxo_id := if minting then s.state.next_utxo_id else s.state.next_utxo_id + 1
      utxo_lifecycle := if minting then s.state.utxo_lifecycle else Quint.Map.put s.state.utxo_lifecycle target .Live
      enabled_methods := if minting then s.state.enabled_methods else Quint.Map.put s.state.enabled_methods target (Quint.Set.ofList [])
      abi_method_count := if minting then s.state.abi_method_count else Quint.Map.put s.state.abi_method_count target 0
      abi_registrations := if minting then s.state.abi_registrations else Quint.Map.put s.state.abi_registrations target []
      curr := target
      effect_local_depth := 0
      instance_stack := s.state.instance_stack ++ [target]
      call_stack := s.state.call_stack ++ [{
        kind := .ConstructorCall, caller := s.state.curr,
        expected_arguments := args, expected_result := «starstream::UNIT_VALUE», expected_identity := some ctor,
        saved_phase := s.state.curr_cid_phase, saved_effect_head := s.state.effect_head,
        saved_effect_depth := s.state.effect_local_depth }]
      curr_cid_phase := .CtorEnterPending } }

theorem constructorStep {events : EventSet} (s : SpecState) (minting : Bool) (ctor : String) (args : List Int) (allowed : Allowed s .NewUtxo)
    (valid : «starstream::valid_value» args = true) (coord : «starstream::is_coord» s.state.curr = true)
    (available : (.CallConstructorEvent { minting, constructor := ctor, arguments := args } : lean_bridge.Event) ∈ events) :
    BridgeStep events s .take_call_constructor (afterConstructor s minting ctor args) := by
  simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_call_constructor.ext.derived_eq,
    take_call_constructor.ext.tr]
  refine ⟨.CallConstructorEvent { minting, constructor := ctor, arguments := args }, available, rfl, ?_⟩
  cases minting <;> exact ⟨allowed, valid, coord, rfl⟩

/-- The UTXO enters the constructor named by the caller. Only the phase changes. -/
def afterEnterConstructor (s : SpecState) (ctor : String) (args : List Int) : SpecState :=
  { last_event := .EnterConstructorEvent { constructor := ctor, arguments := args },
    state := { s.state with curr_cid_phase := .ConstructorExecuting } }

theorem enterConstructorStep {events : EventSet} (s : SpecState) (ctor : String) (args : List Int)
    (allowed : Allowed s .EnterConstructor) (utxo : «starstream::is_utxo» s.state.curr = true)
    (valid : «starstream::valid_value» args = true)
    (kind : («utils::last» s.state.call_stack).kind = .ConstructorCall)
    (arguments : («utils::last» s.state.call_stack).expected_arguments = args)
    (identity : («utils::last» s.state.call_stack).expected_identity = some ctor)
    (available : (.EnterConstructorEvent { constructor := ctor, arguments := args } : lean_bridge.Event) ∈ events) :
    BridgeStep events s .take_enter_constructor (afterEnterConstructor s ctor args) := by
  simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_enter_constructor.ext.derived_eq,
    take_enter_constructor.ext.tr]
  refine ⟨.EnterConstructorEvent { constructor := ctor, arguments := args }, available, rfl, ?_⟩
  exact ⟨allowed, utxo, valid, kind, arguments, identity, rfl⟩

/-- Mint entry records the type ID of the new token. -/
def afterEnterMint (s : SpecState) (ctor : String) (args : List Int) (tokenTypeId : Int) : SpecState :=
  { last_event := .EnterMintEvent { constructor := ctor, arguments := args, token_type_id := tokenTypeId },
    state := { s.state with
      curr_cid_phase := .ConstructorExecuting
      token_type_ids := Quint.Map.put s.state.token_type_ids s.state.curr tokenTypeId } }

theorem enterMintStep {events : EventSet} (s : SpecState) (ctor : String) (args : List Int) (tokenTypeId : Int)
    (allowed : Allowed s .EnterConstructor) {i : Int} (token : s.state.curr = .Token i)
    (valid : «starstream::valid_value» args = true)
    (kind : («utils::last» s.state.call_stack).kind = .ConstructorCall)
    (arguments : («utils::last» s.state.call_stack).expected_arguments = args)
    (identity : («utils::last» s.state.call_stack).expected_identity = some ctor)
    (available : (.EnterMintEvent { constructor := ctor, arguments := args, token_type_id := tokenTypeId } :
      lean_bridge.Event) ∈ events) :
    BridgeStep events s .take_enter_mint_23 (afterEnterMint s ctor args tokenTypeId) := by
  simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_enter_mint_23.ext.derived_eq,
    take_enter_mint_23.ext.tr]
  refine ⟨.EnterMintEvent { constructor := ctor, arguments := args, token_type_id := tokenTypeId },
    available, rfl, allowed, ?_, valid, kind, arguments, identity, rfl⟩
  simp [FieldRepresentation.get, getFrom, token]

def afterSkip (s : SpecState) (i : Int) : SpecState :=
  { last_event := .SkipEffectHandlerEvent, state := { s.state with
      effect_head := (Quint.List.nth s.state.effect_arena i).parent } }

theorem skipStep {events : EventSet} (s : SpecState) (i : Int) (effect : String) (allowed : Allowed s .SkipEffectHandler)
    (kind : («utils::last» s.state.call_stack).kind = .EffectCall)
    (identity : («utils::last» s.state.call_stack).expected_identity = some effect)
    (head : s.state.effect_head = some i) (absent : effect ∉ (Quint.List.nth s.state.effect_arena i).effects)
    (available : (.SkipEffectHandlerEvent : lean_bridge.Event) ∈ events) :
    BridgeStep events s .take_skip_effect_handler_8 (afterSkip s i) := by
  simp only [BridgeStep, relationalTransitionSystem, Next, NextAct,
    take_skip_effect_handler_8.ext.derived_eq, take_skip_effect_handler_8.ext.tr]
  refine ⟨.SkipEffectHandlerEvent, available, rfl, ?_⟩
  refine ⟨allowed, kind, ?_, ?_, ?_, ?_⟩ <;> reduceFields <;> simp only [identity, head]
  · exact absent
  · rfl

def afterEnter (s : SpecState) (i id : Int) (effect : String) (args : List Int) : SpecState :=
  let scope := Quint.List.nth s.state.effect_arena i
  { last_event := .EnterEffectHandlerEvent { frame_id := id, effect := effect, arguments := args },
    state := { s.state with
      curr := scope.owner, effect_head := scope.parent, effect_local_depth := 0, curr_cid_phase := .EffectHandlerExecuting } }

theorem enterStep {events : EventSet} (s : SpecState) (i id : Int) (effect : String) (args : List Int)
    (allowed : Allowed s .EnterEffectHandler) (valid : «starstream::valid_value» args = true)
    (kind : («utils::last» s.state.call_stack).kind = .EffectCall)
    (identity : («utils::last» s.state.call_stack).expected_identity = some effect)
    (arguments : («utils::last» s.state.call_stack).expected_arguments = args)
    (head : s.state.effect_head = some i) (member : effect ∈ (Quint.List.nth s.state.effect_arena i).effects)
    (frame : (Quint.List.nth s.state.effect_arena i).frame_id = id)
    (available : (.EnterEffectHandlerEvent { frame_id := id, effect := effect, arguments := args } : lean_bridge.Event) ∈ events) :
    BridgeStep events s .take_enter_effect_handler_11 (afterEnter s i id effect args) := by
  simp only [BridgeStep, relationalTransitionSystem, Next, NextAct,
    take_enter_effect_handler_11.ext.derived_eq, take_enter_effect_handler_11.ext.tr]
  refine ⟨.EnterEffectHandlerEvent { frame_id := id, effect := effect, arguments := args }, available, rfl, ?_⟩
  refine ⟨allowed, valid, kind, identity, arguments, ?_, ?_, ?_, ?_⟩ <;> reduceFields <;> simp only [head]
  · exact member
  · exact frame
  · rfl

def afterExit (s : SpecState) (result : List Int) : SpecState :=
  let frame := «utils::last» s.state.call_stack
  { last_event := .ExitEffectHandlerEvent result, state := { s.state with
      call_stack := Quint.List.replaceAt s.state.call_stack (Quint.List.length s.state.call_stack - 1)
        { frame with expected_result := result }
      effect_head := frame.saved_effect_head
      effect_local_depth := frame.saved_effect_depth
      curr_cid_phase := .EffectResumePending } }

theorem exitStep {events : EventSet} (s : SpecState) (result : List Int) (allowed : Allowed s .ExitEffectHandler)
    (valid : «starstream::valid_value» result = true)
    (kind : («utils::last» s.state.call_stack).kind = .EffectCall)
    (balanced : s.state.effect_local_depth = 0)
    (available : (.ExitEffectHandlerEvent result : lean_bridge.Event) ∈ events) :
    BridgeStep events s .take_exit_effect_handler (afterExit s result) := by
  simp only [BridgeStep, relationalTransitionSystem, Next, NextAct,
    take_exit_effect_handler.ext.derived_eq, take_exit_effect_handler.ext.tr]
  refine ⟨.ExitEffectHandlerEvent result, available, rfl, ?_⟩
  exact ⟨allowed, valid, kind, balanced, rfl⟩

def afterResume (s : SpecState) (result : List Int) : SpecState :=
  let frame := «utils::last» s.state.call_stack
  { last_event := .ResumeEffectEvent result, state := { s.state with
      call_stack := «utils::pop_last» s.state.call_stack
      curr := frame.caller
      curr_cid_phase := frame.saved_phase } }

theorem resumeStep {events : EventSet} (s : SpecState) (result : List Int) (allowed : Allowed s .ResumeEffect)
    (valid : «starstream::valid_value» result = true)
    (kind : («utils::last» s.state.call_stack).kind = .EffectCall)
    (expected : («utils::last» s.state.call_stack).expected_result = result)
    (available : (.ResumeEffectEvent result : lean_bridge.Event) ∈ events) :
    BridgeStep events s .take_resume_effect (afterResume s result) := by
  simp only [BridgeStep, relationalTransitionSystem, Next, NextAct,
    take_resume_effect.ext.derived_eq, take_resume_effect.ext.tr]
  refine ⟨.ResumeEffectEvent result, available, rfl, ?_⟩
  exact ⟨allowed, valid, kind, expected, rfl⟩

/-- Both receive actions pop the instance and the call frame and restore the saved phase. -/
def afterReceiving (s : SpecState) (event : lean_bridge.Event) (curr : CoroutineId)
    (resolver : Quint.Map ResourceKey CoroutineId) : SpecState :=
  { last_event := event, state := { s.state with
      instance_stack := «utils::pop_last» s.state.instance_stack
      call_stack := «utils::pop_last» s.state.call_stack
      curr := curr, resource_resolver := resolver
      curr_cid_phase := («utils::last» s.state.call_stack).saved_phase } }

def afterReceive (s : SpecState) (result : List Int) : SpecState :=
  afterReceiving s (.ReceiveCallResultEvent result) («utils::last» s.state.call_stack).caller s.state.resource_resolver

theorem receiveStep {events : EventSet} (s : SpecState) (result : List Int) (allowed : Allowed s .ReceiveCallResult)
    (valid : «starstream::valid_value» result = true)
    (caller : («utils::last» s.state.call_stack).caller = s.state.curr)
    (expected : («utils::last» s.state.call_stack).expected_result = result)
    (available : (.ReceiveCallResultEvent result : lean_bridge.Event) ∈ events) :
    BridgeStep events s .take_receive_call_result (afterReceive s result) := by
  simp only [BridgeStep, relationalTransitionSystem, Next, NextAct,
    take_receive_call_result.ext.derived_eq, take_receive_call_result.ext.tr]
  refine ⟨.ReceiveCallResultEvent result, available, rfl, ?_⟩
  exact ⟨allowed, valid, caller, expected, rfl⟩

def handleKey (s : SpecState) (handle : Int) : ResourceKey :=
  { holder := s.state.curr, handle := handle }

def resolved (s : SpecState) (handle : Int) : CoroutineId :=
  Quint.Map.get s.state.resource_resolver (handleKey s handle)

/-- Claim the token for the destination UTXO and call its attachment callback. -/
def afterAttach (s : SpecState) (token destination : Int) : SpecState :=
  let target := resolved s token
  { last_event := .AttachEvent { token, destination }, state := { s.state with
      token_owners := Quint.Map.put s.state.token_owners target (resolved s destination)
      curr := target
      curr_cid_phase := .CallEnterPending
      effect_local_depth := 0
      instance_stack := s.state.instance_stack ++ [target]
      call_stack := s.state.call_stack ++ [{
        kind := .ProgramCall, caller := s.state.curr,
        expected_arguments := «starstream::UNIT_VALUE», expected_result := «starstream::UNIT_VALUE»,
        expected_identity := none, saved_phase := s.state.curr_cid_phase,
        saved_effect_head := s.state.effect_head, saved_effect_depth := s.state.effect_local_depth }] } }

theorem attachStep {events : EventSet} (s : SpecState) (token destination : Int)
    (allowed : Allowed s .CallMethod) (coord : «starstream::is_coord» s.state.curr = true)
    (receiver : handleKey s token ∈ s.state.resource_resolver)
    (dest : handleKey s destination ∈ s.state.resource_resolver)
    {i j : Int} (target : resolved s token = .Token i) (owner : resolved s destination = .Utxo j)
    (detached : resolved s token ∉ s.state.token_owners)
    (available : (.AttachEvent { token, destination } : lean_bridge.Event) ∈ events) :
    BridgeStep events s .take_attach_32 (afterAttach s token destination) := by
  simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_attach_32.ext.derived_eq,
    take_attach_32.ext.tr]
  refine ⟨.AttachEvent { token, destination }, available, rfl, allowed, coord, ?_, ?_, ?_, ?_, ?_, rfl⟩
  · simpa [handleKey, FieldRepresentation.get, getFrom] using receiver
  · simpa [handleKey, FieldRepresentation.get, getFrom] using dest
  · change (match resolved s token with | .Token _ => true | _ => false) = true
    rw [target]
  · have h : «starstream::is_utxo» (resolved s destination) = true := by rw [owner]; rfl
    exact h
  · simpa [resolved, handleKey, FieldRepresentation.get, getFrom] using detached

/-- The token starts its callback with a local handle for the destination UTXO. -/
def afterEnterAttach (s : SpecState) (destination tokenType : Int) : SpecState :=
  { last_event := .EnterAttachEvent { destination, token_type_id := tokenType }, state := { s.state with
      curr_cid_phase := .Executing
      resource_resolver := Quint.Map.put s.state.resource_resolver (handleKey s destination)
        (Quint.Map.get s.state.token_owners s.state.curr) } }

theorem enterAttachStep {events : EventSet} (s : SpecState) (destination tokenType : Int)
    (allowed : Allowed s .EnterCall) {i : Int} (token : s.state.curr = .Token i)
    (typed : Quint.Map.get s.state.token_type_ids s.state.curr = tokenType)
    (fresh : handleKey s destination ∉ s.state.resource_resolver)
    (available : (.EnterAttachEvent { destination, token_type_id := tokenType } : lean_bridge.Event) ∈ events) :
    BridgeStep events s .take_enter_attach_34 (afterEnterAttach s destination tokenType) := by
  simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_enter_attach_34.ext.derived_eq,
    take_enter_attach_34.ext.tr]
  refine ⟨.EnterAttachEvent { destination, token_type_id := tokenType }, available, rfl, allowed, ?_, typed, ?_, rfl⟩
  · change (match s.state.curr with | .Token _ => true | _ => false) = true
    rw [token]
  · simpa [handleKey, FieldRepresentation.get, getFrom] using fresh

/-- Bind the result handle to the source’s instance and keep the original binding. -/
def afterUpcast (s : SpecState) (source result : Int) : SpecState :=
  { last_event := .UpcastEvent { source, result }, state := { s.state with
      resource_resolver := Quint.Map.put s.state.resource_resolver (handleKey s result)
        (Quint.Map.get s.state.resource_resolver (handleKey s source)) } }

theorem upcastStep {events : EventSet} (s : SpecState) (source result : Int)
    (allowed : Allowed s .Upcast)
    (bound : handleKey s source ∈ s.state.resource_resolver)
    (fresh : handleKey s result ∉ s.state.resource_resolver)
    (available : (.UpcastEvent { source, result } : lean_bridge.Event) ∈ events) :
    BridgeStep events s .take_upcast (afterUpcast s source result) := by
  simp only [BridgeStep, relationalTransitionSystem, Next, NextAct,
    take_upcast.ext.derived_eq, take_upcast.ext.tr]
  refine ⟨.UpcastEvent { source, result }, available, rfl, allowed, ?_, ?_, rfl⟩
  · simpa [handleKey, FieldRepresentation.get, getFrom] using bound
  · simpa [handleKey, FieldRepresentation.get, getFrom] using fresh

def afterReceiveHandle (s : SpecState) (handle : Int) : SpecState :=
  afterReceiving s (.ReceiveNewResourceHandleEvent handle) s.state.curr
    (Quint.Map.put s.state.resource_resolver (handleKey s handle) («utils::last» s.state.instance_stack))

theorem receiveHandleStep {events : EventSet} (s : SpecState) (handle : Int)
    (allowed : Allowed s .ReceiveNewResourceHandle)
    (caller : («utils::last» s.state.call_stack).caller = s.state.curr)
    (fresh : handleKey s handle ∉ s.state.resource_resolver)
    (available : (.ReceiveNewResourceHandleEvent handle : lean_bridge.Event) ∈ events) :
    BridgeStep events s .take_receive_new_resource_handle (afterReceiveHandle s handle) := by
  simp only [BridgeStep, relationalTransitionSystem, Next, NextAct,
    take_receive_new_resource_handle.ext.derived_eq, take_receive_new_resource_handle.ext.tr]
  refine ⟨.ReceiveNewResourceHandleEvent handle, available, rfl, allowed, caller, ?_, rfl⟩
  simpa [handleKey, FieldRepresentation.get, getFrom] using fresh

def afterReturn (s : SpecState) (result : List Int) : SpecState :=
  let frame := «utils::last» s.state.call_stack
  { last_event := .ReturnEvent result, state := { s.state with
      curr := frame.caller
      effect_local_depth := frame.saved_effect_depth
      call_stack := Quint.List.replaceAt s.state.call_stack (Quint.List.length s.state.call_stack - 1)
        { frame with expected_result := result }
      utxo_lifecycle :=
        if «starstream::is_utxo» s.state.curr = true then
          Quint.Map.put s.state.utxo_lifecycle s.state.curr
            (if Quint.Map.get s.state.enabled_methods s.state.curr = Quint.Set.ofList [] then .Consumed else .Live)
        else s.state.utxo_lifecycle
      curr_cid_phase := if frame.kind = .ConstructorCall then .NewResourceHandlePending else .CallResultPending } }

theorem returnStep {events : EventSet} (s : SpecState) (result : List Int) (allowed : Allowed s .Return)
    (valid : «starstream::valid_value» result = true)
    (kind : («utils::last» s.state.call_stack).kind = .ProgramCall ∨
      («utils::last» s.state.call_stack).kind = .ConstructorCall)
    (balanced : s.state.effect_local_depth = 0)
    (unit : («utils::last» s.state.call_stack).kind = .ConstructorCall ∨ (∃ i, s.state.curr = .Token i) →
      («utils::last» s.state.call_stack).expected_result = result)
    (available : (.ReturnEvent result : lean_bridge.Event) ∈ events) :
    BridgeStep events s .take_return_ (afterReturn s result) := by
  simp only [BridgeStep, relationalTransitionSystem, Next, NextAct, take_return_.ext.derived_eq, take_return_.ext.tr]
  refine ⟨.ReturnEvent result, available, rfl, allowed, valid, kind, balanced, ?_, ?_⟩
  · intro special
    apply unit
    rcases special with special | token
    · exact Or.inl special
    · right
      revert token
      reduceFields
      cases s.state.curr <;> simp
  · reduceFields
    rfl

end TraceRefinement
