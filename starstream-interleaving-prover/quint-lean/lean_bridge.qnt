module lean_bridge {
  import starstream.* from "../../starstream-interleaving-spec/spec/starstream"
  import utils.* from "../../starstream-interleaving-spec/spec/utils"

  type Event = Start
    | AssertSignedByEvent(int)
    | PopEffectHandlerFrameEvent
    | PushEffectHandlerFrameEvent(int)
    | AddEffectHandlerEvent(str)
    | RaiseEffectEvent({ effect: str, arguments: StarstreamValue })
    | SkipEffectHandlerEvent
    | EnterEffectHandlerEvent({ frame_id: int, effect: str, arguments: StarstreamValue })
    | ExitEffectHandlerEvent(StarstreamValue)
    | ResumeEffectEvent(StarstreamValue)
    | ReceiveCallResultEvent(StarstreamValue)
    | ReturnEvent(StarstreamValue)
    | SetStorageEvent(StarstreamValue)
    | SetTokenStorageEvent({ storage: StarstreamValue, token_type_id: int })
    | PreloadMethodEvent(MethodSelector)
    | BeginExecutionEvent({ script: ScriptIdentity, arguments: StarstreamValue, ids: List[int] })
    | CallCoordinatorEvent({ script: ScriptIdentity, arguments: StarstreamValue, resources: ResourceArguments })
    | CallConstructorEvent({ minting: bool, constructor: ConstructorIdentity, arguments: StarstreamValue })
    | EnterMintEvent({ constructor: ConstructorIdentity, arguments: StarstreamValue, token_type_id: int })
    | EnterConstructorEvent({ constructor: ConstructorIdentity, arguments: StarstreamValue })
    | YieldBeginEvent
    | RegisterMethodEvent(MethodSelector)
    | ReceiveNewResourceHandleEvent(ResourceHandle)
    | CallMethodEvent({ resource: ResourceHandle, method: MethodSelector, arguments: StarstreamValue })
    | HasMethodEvent({ resource: ResourceHandle, method: MethodSelector, present: bool })
    | UpcastEvent({ source: ResourceHandle, result: ResourceHandle })
    | AttachEvent({ token: ResourceHandle, destination: ResourceHandle })
    | EnterAttachEvent({ destination: ResourceHandle, token_type_id: int })
    | EnterCallEvent({ identity: EventIdentity, arguments: StarstreamValue, resources: ResourceArguments })
    | GetStorageEvent(StarstreamValue)
    | GetTokenStorageEvent({ token_type_id: int, storage: StarstreamValue })
    | ReadAbiEvent(MethodSelector)
    | SkipConsumedEvent
    | FinalizeCoordinatorEvent
    | FinishTransactionEvent
    | TransactionCompleteEvent
    | ExecutionCompleteEvent

  // The circuit trace supplies one set of events for the entire replay.
  const events: Set[Event]
  var last_event: Event

  action init = all { state' = new_tx, last_event' = Start }

  // Keep the transaction initializer and IO projection available to Lean.
  // The execution-only init and the step relation do not reference them.
  pure def initial_transaction(owners: List[int], signers: Set[int]): State =
    new_transaction(owners, signers)
  pure def observed_transaction(s: State): Option[TransactionStatement] = transaction_statement(s)

  action take(event: Event): bool = all {
    match event {
      | Start => all { false, state' = state }
      | AssertSignedByEvent(k) => assert_signed_by(k)
      | PopEffectHandlerFrameEvent => pop_effect_handler_frame
      | PushEffectHandlerFrameEvent(id) => push_effect_handler_frame(id)
      | AddEffectHandlerEvent(effect) => add_effect_handler(effect)
      | RaiseEffectEvent(e) => raise_effect(e.effect, e.arguments)
      | SkipEffectHandlerEvent => skip_effect_handler
      | EnterEffectHandlerEvent(e) => enter_effect_handler(e.frame_id, e.effect, e.arguments)
      | ExitEffectHandlerEvent(result) => exit_effect_handler({ value: result })
      | ResumeEffectEvent(result) => resume_effect({ value: result })
      | ReceiveCallResultEvent(result) => receive_call_result({ value: result })
      | ReturnEvent(result) => return({ value: result })
      | SetStorageEvent(storage) => set_storage(storage)
      | SetTokenStorageEvent(e) => set_token_storage(e.storage, e.token_type_id)
      | PreloadMethodEvent(method) => preload_method(method)
      | BeginExecutionEvent(e) => begin_execution_resources(e.script, e.arguments, e.ids)
      | CallCoordinatorEvent(e) => call_coordinator_resources(e.script, e.arguments, e.resources)
      | CallConstructorEvent(e) => call_constructor(e.minting, e.constructor, e.arguments)
      | EnterMintEvent(e) => enter_mint(e.constructor, e.arguments, e.token_type_id)
      | EnterConstructorEvent(e) => enter_constructor(e.constructor, e.arguments)
      | YieldBeginEvent => yield_begin
      | RegisterMethodEvent(method) => register_method(method)
      | ReceiveNewResourceHandleEvent(handle) => receive_new_resource_handle({ value: handle })
      | CallMethodEvent(e) => call_method(e.resource, e.method, e.arguments)
      | HasMethodEvent(e) => has_method(e.resource, e.method, { value: e.present })
      | UpcastEvent(e) => upcast(e.source, e.result)
      | AttachEvent(e) => attach(e.token, e.destination)
      | EnterAttachEvent(e) => enter_attach(e.destination, e.token_type_id)
      | EnterCallEvent(e) => enter_call_resources(e.identity, e.arguments, e.resources)
      | GetStorageEvent(storage) => get_storage({ value: storage })
      | GetTokenStorageEvent(e) => get_token_storage(e.token_type_id, { value: e.storage })
      | ReadAbiEvent(method) => read_abi(method)
      | SkipConsumedEvent => skip_consumed
      | FinalizeCoordinatorEvent => finalize_coordinator
      | FinishTransactionEvent => finish_transaction
      | TransactionCompleteEvent => transaction_complete
      | ExecutionCompleteEvent => execution_complete
    },
    last_event' = event,
  }

  action step = {
    nondet event = events.oneOf()
    take(event)
  }
}
