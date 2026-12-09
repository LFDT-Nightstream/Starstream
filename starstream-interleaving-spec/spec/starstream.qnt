module starstream {
  // a spec that is meant to be as close to the circuit as possible
  //
  // execution actions in this module correspond roughly with one host call
  // (core wasm host call)
  //
  // similarly, each action should map to a single opcode in the circuit
  //
  // invariants are for things that we DO NOT prove, we can use Quint's
  // simulation or model checking to have confidence that those hold
  //
  // (conditional on whether the bounded domains for model checking and the
  // simulator are representative)
  import utils.* from "./utils"

  // Opaque object root: four centered Goldilocks representatives in
  // [-(p-1)/2, (p-1)/2], which fit the evaluator's signed 64-bit integers.
  // The program proof owns schema/length framing and payload hashing.
  type StarstreamValue = List[int]
  // Unit is emitted as four constants, not as an empty-object hash.
  pure val UNIT_VALUE = List(0, 0, 0, 0)
  // (p-1)/2, written directly to avoid evaluating 2^64 or p in Quint.
  pure val FIELD_HALF = 9223372034707292160
  type ResourceHandle = int
  type EventIdentity = str
  // The receiver's registered ABI determines which method selectors it accepts.
  type MethodSelector = EventIdentity
  // Both identities include the target contract digest and identify a specific export.
  type ConstructorIdentity = EventIdentity
  type ScriptIdentity = EventIdentity
  type EffectIdentity = EventIdentity
  // Includes the contract digest and the UTXO or token export name.
  type TypeIdentity = EventIdentity
  type CoroutineId = Coord(int) | Utxo(int) | Token(int)
  pure val ENTRY_COORDINATOR = Coord(1)

  type ResourceKey = {
    holder: CoroutineId,
    handle: ResourceHandle,
  }

  type CurrPhase =
      CtorEnterPending
    | CallEnterPending
    | Executing
    | ConstructorExecuting
    | Registering
    | EffectHandlerPending
    | EffectHandlerExecuting
    | EffectResumePending
    | CallResultPending
    | NewResourceHandlePending

  type CallFrameKind = ProgramCall | ConstructorCall | EffectCall

  type EffectScope = {
    parent: Option[int],
    owner: CoroutineId,
    frame_id: int,
    effects: Set[EffectIdentity],
  }

  type CallFrame = {
    kind: CallFrameKind,
    caller: CoroutineId,
    expected_arguments: StarstreamValue,
    expected_result: StarstreamValue,
    expected_identity: Option[EventIdentity],
    saved_phase: CurrPhase,
    // Caller restoration context; the current head doubles as the search cursor.
    saved_effect_head: Option[int],
    saved_effect_depth: int,
  }

  type UtxoLifecycle = Live | Consumed
  // Running includes output processing once the call stack is empty.
  type TxPhase = Loading | Running | Finished
  type InputUtxo = {
    storage: StarstreamValue,
    methods: List[MethodSelector]
  }
  type OutputUtxo = { utxo: int, storage: StarstreamValue, methods: List[MethodSelector] }
  type InputToken = { owner: int, storage: StarstreamValue }
  type OutputToken = { token: int, owner: int, storage: StarstreamValue }
  type ResourceArguments = List[{ kind: int, handle: int }]
  pure val no_resources: ResourceArguments = List({kind: 0, handle: 0}, {kind: 0, handle: 0}, {kind: 0, handle: 0}, {kind: 0, handle: 0})
  pure val empty_pending_resources: List[Option[CoroutineId]] = List(None, None, None, None)

  // Public entry words are unsigned 32-bit integers. The low two bits tag the
  // coroutine kind and the remaining bits hold its transaction-local index.
  pure val ID_TAG_STRIDE = 4
  pure val UTXO_TAG = 1
  pure val TOKEN_TAG = 2
  pure val EMPTY_ENTRY_SLOT = 0
  pure val RESOURCE_SLOTS = 4
  pure def is_u32(word: int): bool = 0 <= word and word < 2^32

  pure def encode_coroutine_id(id: CoroutineId): int = match id {
    | Coord(index) => index * ID_TAG_STRIDE
    | Utxo(index) => index * ID_TAG_STRIDE + UTXO_TAG
    | Token(index) => index * ID_TAG_STRIDE + TOKEN_TAG
  }

  // Only UTXOs and tokens are valid entry resources. The caller checks that
  // a word with no decoded resource is exactly EMPTY_ENTRY_SLOT.
  pure def decode_entry_resource(word: int): Option[CoroutineId] = {
    val tag = word % ID_TAG_STRIDE
    val index = word / ID_TAG_STRIDE
    if (not(is_u32(word))) None
    else if (tag == UTXO_TAG) Some(Utxo(index))
    else if (tag == TOKEN_TAG) Some(Token(index))
    else None
  }

  pure def entry_resource_ids(resources: List[CoroutineId]): List[int] = {
    val words = resources.foldl(List(), (acc, id) => acc.append(encode_coroutine_id(id)))
    range(words.length(), RESOURCE_SLOTS).foldl(words, (acc, _) => acc.append(EMPTY_ENTRY_SLOT))
  }

  type EntryCall = { script: ScriptIdentity, arguments: StarstreamValue, resource_ids: List[int] }

  // just a tagged type so that the action signature reflects what's input and
  // output (in the corresponding wasm function)
  type Output[t] = { value: t }

  type State = {
    tx_phase: TxPhase,
    // The entry script call of the statement; execution-only replay has none.
    tx_entry: Option[EntryCall],
    pending_resources: List[Option[CoroutineId]],
    tx_signers: Set[int],
    input_tokens: List[InputToken],
    output_tokens: List[OutputToken],
    tx_inputs: List[InputUtxo],
    // Initial preload sequences, framed per input and unchanged by execution.
    loaded_input_methods: List[List[MethodSelector]],
    tx_outputs: List[OutputUtxo],
    output_cursor: int,
    outputs_seen: int,
    // Coordinators are allocated per call; Coord(0) is the transaction context.
    next_coordinator_id: int,
    next_coordinator_to_finalize: int,
    curr: CoroutineId,
    call_stack: List[CallFrame],
    effect_arena: List[EffectScope],
    // Visible chain during execution; candidate cursor during pending search.
    effect_head: Option[int],
    // Scopes pushed by the current invocation and not yet popped; these are
    // the top nodes of the visible chain. During a pending search this is
    // still the raiser's count.
    effect_local_depth: int,
    // Program invocations remain through Receive* for resource-handle binding.
    // Handler entry changes curr, but not this stack; search follows effect_arena parent links.
    instance_stack: List[CoroutineId],
    curr_cid_phase: CurrPhase,
    utxo_lifecycle: CoroutineId -> UtxoLifecycle,
    next_token_id: int,
    next_utxo_id: int,
    enabled_methods: CoroutineId -> Set[MethodSelector],
    // Current-generation registrations, including duplicates (maximum 255).
    // The pre-increment count is the ordinal of the new registration in the circuit.
    abi_method_count: CoroutineId -> int,
    abi_registrations: CoroutineId -> List[MethodSelector],
    abi_read_remaining: int,
    abi_read_ordinal: int,
    token_interfaces: CoroutineId -> int,
    token_owners: CoroutineId -> CoroutineId,
    // Declared once, by the input setter or the constructor or mint entry.
    resource_types: CoroutineId -> TypeIdentity,
    // Each handle is local to its holder. Multiple handles can resolve to the same coroutine.
    resource_resolver: ResourceKey -> CoroutineId,
  }

  var state: State

  type Opcode =
      NewUtxo
    | ReceiveNewResourceHandle
    | EnterConstructor
    | CallCoordinator
    | CallMethod
    | ReceiveCallResult
    | EnterCall
    | RaiseEffect
    | PushEffectHandlerFrame
    | AssertSignedBy
    | HasMethod
    | DeclareType
    | HasType
    | Downcast
    | Upcast
    | AddEffectHandler
    | PopEffectHandlerFrame
    | SkipEffectHandler
    | EnterEffectHandler
    | ExitEffectHandler
    | ResumeEffect
    | Return
    | YieldBegin
    | RegisterMethod

  def action_allowed(op: Opcode): bool = all {
    // begin_execution is the only Loading -> Running transition
    state.tx_phase == Running,
    // begin_execution pushes the entry frame, so an empty call stack is a
    // termination condition
    state.call_stack.length() > 0,
    // Opcodes supported in the token handlers.
    match state.curr {
      | Token(_) => Set(EnterConstructor, EnterCall, HasMethod, DeclareType, HasType, Downcast, Upcast, AssertSignedBy, Return).contains(op)
      | _ => true
    },
    match op {
      | NewUtxo => state.curr_cid_phase == Executing or state.curr_cid_phase == EffectHandlerExecuting
      | ReceiveNewResourceHandle => state.curr_cid_phase == NewResourceHandlePending
      | EnterConstructor => state.curr_cid_phase == CtorEnterPending
      | CallCoordinator => state.curr_cid_phase == Executing or state.curr_cid_phase == EffectHandlerExecuting
      | CallMethod => state.curr_cid_phase == Executing or state.curr_cid_phase == EffectHandlerExecuting
      | ReceiveCallResult => state.curr_cid_phase == CallResultPending
      | EnterCall => state.curr_cid_phase == CallEnterPending
      | Return =>
          state.curr_cid_phase == Executing or
          state.curr_cid_phase == ConstructorExecuting or
          state.curr_cid_phase == Registering
      // The first `utxo-context.resume()` moves the invocation out of
      // Executing, so this also forbids a second resume in that invocation.
      // Revisit if the runtime/language is intended to allow that.
      | YieldBegin => state.curr_cid_phase == Executing
      | RegisterMethod =>
          state.curr_cid_phase == ConstructorExecuting or
          state.curr_cid_phase == Registering
      | RaiseEffect =>
          state.curr_cid_phase == Executing or
          state.curr_cid_phase == ConstructorExecuting or
          state.curr_cid_phase == EffectHandlerExecuting
      | PushEffectHandlerFrame => guest_executing
      | HasMethod => guest_executing
      | DeclareType => state.curr_cid_phase == ConstructorExecuting
      | HasType => guest_executing
      | Downcast => guest_executing
      | Upcast => guest_executing
      | AssertSignedBy => guest_executing
      | AddEffectHandler => guest_executing
      | PopEffectHandlerFrame => guest_executing
      | SkipEffectHandler => state.curr_cid_phase == EffectHandlerPending
      | EnterEffectHandler => state.curr_cid_phase == EffectHandlerPending
      | ExitEffectHandler => state.curr_cid_phase == EffectHandlerExecuting
      | ResumeEffect => state.curr_cid_phase == EffectResumePending
    }
  }

  // Registration calls can execute in a live guest body, including cleanup
  // after registration. They cannot interleave with pending call boundaries.
  def guest_executing: bool =
    state.curr_cid_phase == Executing or
    state.curr_cid_phase == ConstructorExecuting or
    state.curr_cid_phase == Registering or
    state.curr_cid_phase == EffectHandlerExecuting

  pure def is_utxo(cid: CoroutineId): bool =
    match cid {
      | Utxo(_) => true
      | Coord(_) => false
      | Token(_) => false
    }

  pure def is_coord(cid: CoroutineId): bool =
    match cid {
      | Coord(_) => true
      | Utxo(_) => false
      | Token(_) => false
    }

  pure def valid_value(value: StarstreamValue): bool =
    value.length() == 4 and
      value.foldl(true, (valid, word) => valid and -FIELD_HALF <= word and word <= FIELD_HALF)

  // the init action is in sim.qnt, or in the generated test modules
  //
  // that makes it easier to add ghost variables to the state later for
  // verification/tracing purposes
  // The transaction context is Coord(0). It owns no trace and runs no code:
  // begin_execution is its (host-synthesized) call into the entry script.
  pure def new_tx(): State = {
    tx_phase: Loading,
    tx_entry: None,
    pending_resources: empty_pending_resources,
    tx_signers: Set(),
    input_tokens: List(),
    output_tokens: List(),
    tx_inputs: List(),
    loaded_input_methods: List(),
    tx_outputs: List(),
    output_cursor: 0,
    outputs_seen: 0,
    next_coordinator_id: 1,
    next_coordinator_to_finalize: 1,
    curr: Coord(0),
    instance_stack: List(),
    effect_arena: List(),
    effect_head: None,
    effect_local_depth: 0,
    call_stack: List(),
    curr_cid_phase: Executing,
    utxo_lifecycle: Map(),
    next_token_id: 0,
    next_utxo_id: 0,
    enabled_methods: Map(),
    abi_method_count: Map(),
    abi_registrations: Map(),
    abi_read_remaining: 0,
    abi_read_ordinal: 0,
    token_interfaces: Map(),
    token_owners: Map(),
    resource_types: Map(),
    resource_resolver: Map(),
  }

  // Execution-only tests use new_tx; transaction replay includes the boundaries.
  pure def new_transaction(entry: EntryCall, inputs: List[InputUtxo], outputs: List[OutputUtxo]): State = {
    tx_entry: Some(entry), tx_inputs: inputs, tx_outputs: outputs, ...new_tx
  }

  def last_input_has_abi: bool = state.next_utxo_id == 0 or
    not(state.enabled_methods.get(Utxo(state.next_utxo_id - 1)).is_empty_set())

  action set_storage(ty: TypeIdentity, storage: StarstreamValue): bool = all {
    state.tx_phase == Loading,
    state.next_token_id == 0,
    last_input_has_abi,
    state.next_utxo_id < state.tx_inputs.length(),
    valid_value(storage),
    // Keep statement binding local for simulation. The circuit needs no per-step
    // equality to tx_inputs: the transaction IO commitment binds this storage.
    // TODO(proof): Authenticate the digest endpoints through the proof statement.
    storage == state.tx_inputs[state.next_utxo_id].storage,
    val target = Utxo(state.next_utxo_id)
    state' = {
      next_utxo_id: state.next_utxo_id + 1,
      utxo_lifecycle: state.utxo_lifecycle.put(target, Live),
      enabled_methods: state.enabled_methods.put(target, Set()),
      abi_method_count: state.abi_method_count.put(target, 0),
      abi_registrations: state.abi_registrations.put(target, List()),
      loaded_input_methods: state.loaded_input_methods.append(List()),
      resource_types: state.resource_types.put(target, ty),
      ...state
    }
  }

  action set_token_storage(ty: TypeIdentity, storage: StarstreamValue, interface_id: int): bool = all {
    state.tx_phase == Loading,
    valid_value(storage),
    match state.tx_entry {
      | None => true // Execution-only fixtures may supply a detached token.
      | Some(_) => state.next_token_id < state.input_tokens.length() and
                   storage == state.input_tokens[state.next_token_id].storage
    },
    all {
      state' = {
        next_token_id: state.next_token_id + 1,
        token_interfaces: state.token_interfaces.put(Token(state.next_token_id), interface_id),
        resource_types: state.resource_types.put(Token(state.next_token_id), ty),
        token_owners: match state.tx_entry {
          | None => state.token_owners
          | Some(_) => state.token_owners.put(Token(state.next_token_id), Utxo(state.input_tokens[state.next_token_id].owner))
        },
        ...state
      }
    }
  }

  // Host-synthesized from the input's stored ABI, not emitted by wasm.
  action preload_method(method: MethodSelector): bool = all {
    state.tx_phase == Loading,
    state.next_token_id == 0,
    state.next_utxo_id > 0,
    state.abi_method_count.get(Utxo(state.next_utxo_id - 1)) < 255,
    state' = {
      abi_method_count: state.abi_method_count.setBy(Utxo(state.next_utxo_id - 1), count => count + 1),
      abi_registrations: state.abi_registrations.setBy(Utxo(state.next_utxo_id - 1), methods => methods.append(method)),
      loaded_input_methods: state.loaded_input_methods.replaceAt(
        state.next_utxo_id - 1,
        state.loaded_input_methods.last().append(method)
      ),
      enabled_methods: state.enabled_methods.setBy(
        Utxo(state.next_utxo_id - 1),
        prev => prev.insert(method)
      ),
      ...state
    }
  }

  def inputs_loaded: bool = all {
    last_input_has_abi,
    state.next_utxo_id == state.tx_inputs.length(),
    state.tx_entry == None or state.next_token_id == state.input_tokens.length(),
  }

  def finalization_allowed: bool = all {
    state.tx_phase == Running,
    state.call_stack.length() == 0,
  }

  action get_storage(storage: Output[StarstreamValue]): bool = all {
    state.abi_read_remaining == 0,
    finalization_allowed,
    state.output_cursor < state.next_utxo_id,
    state.utxo_lifecycle.get(Utxo(state.output_cursor)) == Live,
    state.outputs_seen < state.tx_outputs.length(),
    state.tx_outputs[state.outputs_seen].utxo == state.output_cursor,
    valid_value(storage.value),
    storage.value == state.tx_outputs[state.outputs_seen].storage,
    state.tx_outputs[state.outputs_seen].methods.length() == state.abi_method_count.get(Utxo(state.output_cursor)),
    state' = { output_cursor: state.output_cursor + 1, outputs_seen: state.outputs_seen + 1,
      abi_read_remaining: state.abi_method_count.get(Utxo(state.output_cursor)), abi_read_ordinal: 0, ...state }
  }

  action get_token_storage(interface_id: int, storage: Output[StarstreamValue]): bool = all {
    finalization_allowed,
    state.abi_read_remaining == 0,
    val i = state.output_cursor - state.next_utxo_id
    all {
      state.output_tokens.indices().contains(i),
      i < state.next_token_id,
      state.output_tokens[i].token == i,
      state.token_interfaces.get(Token(i)) == interface_id,
      state.token_owners.keys().contains(Token(i)),
      state.token_owners.get(Token(i)) == Utxo(state.output_tokens[i].owner),
      valid_value(storage.value),
      storage.value == state.output_tokens[i].storage,
      state' = { output_cursor: state.output_cursor + 1, ...state }
    }
  }

  // Host-synthesized final ABI enumeration, not a wasm event.
  action read_abi(method: MethodSelector): bool = all {
    state.tx_phase == Running,
    state.abi_read_remaining > 0,
    state.abi_registrations.get(Utxo(state.output_cursor - 1))[state.abi_read_ordinal] == method,
    state.tx_outputs[state.outputs_seen - 1].methods[state.abi_read_ordinal] == method,
    state' = { abi_read_remaining: state.abi_read_remaining - 1,
      abi_read_ordinal: state.abi_read_ordinal + 1, ...state }
  }

  action skip_consumed: bool = all {
    state.abi_read_remaining == 0,
    finalization_allowed,
    state.output_cursor < state.next_utxo_id,
    state.utxo_lifecycle.get(Utxo(state.output_cursor)) == Consumed,
    state' = { output_cursor: state.output_cursor + 1, ...state }
  }

  // Host-synthesized root enumeration; hashing belongs to the circuit.
  // Enumerate Coord(1)..Coord(next_coordinator_id - 1), including the root.
  action finalize_coordinator: bool = all {
    finalization_allowed,
    state.abi_read_remaining == 0,
    state.output_cursor == state.next_utxo_id + state.next_token_id,
    state.next_coordinator_to_finalize < state.next_coordinator_id,
    state' = {
      next_coordinator_to_finalize: state.next_coordinator_to_finalize + 1,
      ...state
    }
  }

  action finish_transaction: bool = all {
    state.next_coordinator_to_finalize == state.next_coordinator_id,
    state.abi_read_remaining == 0,
    finalization_allowed,
    state.output_cursor == state.next_utxo_id + state.next_token_id,
    state.outputs_seen == state.tx_outputs.length(),
    // Deferred statement binding; a framed preload digest can implement this.
    state.loaded_input_methods == state.tx_inputs.foldl(
      List(), (methods, input) => methods.append(input.methods)),
    state' = { tx_phase: Finished, ...state }
  }

  action transaction_complete: bool = all {
    state.next_token_id == state.output_tokens.length(),
    state.input_tokens.indices().forall(i => state.tx_inputs.indices().contains(state.input_tokens[i].owner)),
    state.output_tokens.indices().forall(i => {
      val output = state.output_tokens[i]
      all {
        output.token == i,
        valid_value(output.storage),
        state.tx_outputs.indices().exists(j => state.tx_outputs[j].utxo == output.owner),
      }
    }),
    state.tx_phase == Finished,
    state' = state,
  }

  // Transfer control to a freshly allocated coordinator. The callee inherits
  // the visible effect chain and must open with a matching enter_call.
  pure def enter_fresh_coordinator(s: State, script: ScriptIdentity, arguments: StarstreamValue): State = {
    val target = Coord(s.next_coordinator_id)
    {
      curr: target,
      next_coordinator_id: s.next_coordinator_id + 1,
      instance_stack: s.instance_stack.append(target),
      curr_cid_phase: CallEnterPending,
      effect_local_depth: 0,
      call_stack: s.call_stack.append({
        kind: ProgramCall,
        caller: s.curr,
        expected_arguments: arguments,
        expected_result: UNIT_VALUE,
        expected_identity: Some(script),
        saved_phase: s.curr_cid_phase,
        saved_effect_head: s.effect_head,
        saved_effect_depth: s.effect_local_depth,
      }),
      ...s
    }
  }

  pure def valid_resources(resources: ResourceArguments): bool = resources.length() == RESOURCE_SLOTS and
    resources.indices().forall(i => {
      val arg = resources[i]
      all {
        is_u32(arg.handle),
        0 <= arg.kind and arg.kind <= 2,
        arg.kind != 0 or arg.handle == 0,
        i == 0 or arg.kind == 0 or resources[i-1].kind != 0,
      }
    })

  def has_resource(holder: CoroutineId, kind: int, handle: int): bool = {
    val key = { holder: holder, handle: handle }
    if (not(state.resource_resolver.keys().contains(key))) false
    else resource_argument_kind(Some(state.resource_resolver.get(key))) == kind
  }

  pure def resource_argument_kind(id: Option[CoroutineId]): int = match id {
    | None => 0
    | Some(cid) => match cid {
      | Utxo(_) => 1
      | Token(_) => 2
      | Coord(_) => -1 // Coordinators cannot be resource arguments.
    }
  }

  def is_loaded_input(id: CoroutineId): bool = match id {
    | Utxo(index) => index < state.next_utxo_id
    | Token(index) => index < state.next_token_id
    | Coord(_) => false
  }

  pure def padding_is_trailing(words: List[int]): bool =
    words.indices().forall(i => (i > 0 and words[i] != EMPTY_ENTRY_SLOT) implies words[i-1] != EMPTY_ENTRY_SLOT)

  // Transaction IO supplies the resolved resource IDs directly.
  action begin_execution(script: ScriptIdentity, arguments: StarstreamValue): bool =
    begin_execution_resources(script, arguments, entry_resource_ids(List()))
  action begin_execution_resources(script: ScriptIdentity, arguments: StarstreamValue, ids: List[int]): bool = all {
    valid_value(arguments),
    state.tx_phase == Loading,
    inputs_loaded,
    ids.length() == RESOURCE_SLOTS,
    padding_is_trailing(ids),
    match state.tx_entry {
      | Some(entry) => entry.script == script and entry.arguments == arguments and entry.resource_ids == ids
      | None => true
    },
    val pending = ids.foldl(List(), (slots, word) => slots.append(decode_entry_resource(word)))
    all {
      ids.indices().forall(i => match pending[i] {
        | Some(resource) => is_loaded_input(resource)
        | None => ids[i] == EMPTY_ENTRY_SLOT
      }),
      state' = { pending_resources: pending, tx_phase: Running, ...enter_fresh_coordinator(state, script, arguments) },
    }
  }

  // A script identity binds the target contract and exported signature.
  // Fresh instances are allocated on every imported call, even for the same script.
  // The caller's handles move to the callee, which binds them on enter_call.
  action call_coordinator(script: ScriptIdentity, arguments: StarstreamValue): bool = call_coordinator_resources(script, arguments, no_resources)
  action call_coordinator_resources(script: ScriptIdentity, arguments: StarstreamValue, resources: ResourceArguments): bool = all {
    valid_value(arguments),
    valid_resources(resources),
    action_allowed(CallCoordinator),
    state.curr.is_coord(),
    resources.indices().forall(i => resources[i].kind == 0 or all {
      has_resource(state.curr, resources[i].kind, resources[i].handle),
      resources.indices().forall(j => j == i or resources[j].kind == 0 or resources[j].handle != resources[i].handle),
    }),
    val ids = resources.foldl(List(), (acc, arg) => {
      val id = if (arg.kind == 0) None
        else Some(state.resource_resolver.get({ holder: state.curr, handle: arg.handle }))
      acc.append(id)
    })
    val moved = resources.foldl(Set(), (acc, arg) =>
      if (arg.kind == 0) acc else acc.union(Set({ holder: state.curr, handle: arg.handle })))
    state' = {
      pending_resources: ids,
      resource_resolver: state.resource_resolver.keys().exclude(moved).mapBy(key => state.resource_resolver.get(key)),
      ...enter_fresh_coordinator(state, script, arguments)
    },
  }

  // triggers on a call to a utxo main function, in a coord script context
  //
  // A constructor identity binds the target contract and UTXO export, as a
  // script identity does for call_coordinator. The new instance must open with
  // a matching enter_constructor.
  action call_constructor(minting: bool, constructor: ConstructorIdentity, arguments: StarstreamValue): bool = {
    val caller = state.curr
    val target = if (minting) Token(state.next_token_id) else Utxo(state.next_utxo_id)

    all {
      action_allowed(NewUtxo),
      valid_value(arguments),
      caller.is_coord(),
      val allocated = if (minting) { {next_token_id: state.next_token_id + 1, ...state} }
      else {
        {
          utxo_lifecycle: state.utxo_lifecycle.put(target, Live),
          next_utxo_id: state.next_utxo_id + 1,
          enabled_methods: state.enabled_methods.put(target, Set()),
          abi_method_count: state.abi_method_count.put(target, 0),
          abi_registrations: state.abi_registrations.put(target, List()),
          ...state
        }
      }
      state' = {
        curr: target,
        effect_local_depth: 0,
        instance_stack: state.instance_stack.append(target),
        call_stack: state.call_stack.append(
          {
            kind: ConstructorCall,
            caller: caller,
            expected_arguments: arguments,
            expected_result: UNIT_VALUE,
            expected_identity: Some(constructor),
            saved_phase: state.curr_cid_phase,
            saved_effect_head: state.effect_head,
            saved_effect_depth: state.effect_local_depth,
          }
        ),
        curr_cid_phase: CtorEnterPending,
        ...allocated
      }
    }
  }

  action new_utxo(constructor: ConstructorIdentity, arguments: StarstreamValue): bool =
    call_constructor(false, constructor, arguments)

  action mint(constructor: ConstructorIdentity, arguments: StarstreamValue): bool =
    call_constructor(true, constructor, arguments)

  action enter_mint(constructor: ConstructorIdentity, arguments: StarstreamValue, interface_id: int): bool = all {
    action_allowed(EnterConstructor),
    match state.curr { | Token(_) => true | _ => false },
    valid_value(arguments),
    state.call_stack.last().kind == ConstructorCall,
    state.call_stack.last().expected_arguments == arguments,
    state.call_stack.last().expected_identity == Some(constructor),
    state' = { curr_cid_phase: ConstructorExecuting,
      token_interfaces: state.token_interfaces.put(state.curr, interface_id), ...state }
  }

  action enter_constructor(constructor: ConstructorIdentity, arguments: StarstreamValue): bool = all {
    all {
      action_allowed(EnterConstructor),
      state.curr.is_utxo(),
      valid_value(arguments),
      state.call_stack.last().kind == ConstructorCall,
      state.call_stack.last().expected_arguments == arguments,
      state.call_stack.last().expected_identity == Some(constructor),

      state' = {
        // Constructors establish generation zero without a preceding runtime
        // `resume` call. Their main body runs before its first registration.
        curr_cid_phase: ConstructorExecuting,
        ...state
      }
    }
  }

  // triggers with utxo-context.resume()
  action yield_begin(): bool = all {
    action_allowed(YieldBegin),
    state.effect_local_depth == 0,
    state.curr.is_utxo(),

    state' = {
      abi_method_count: state.abi_method_count.put(state.curr, 0),
      abi_registrations: state.abi_registrations.put(state.curr, List()),
      curr_cid_phase: Registering,
      enabled_methods:
        // begin yield (a `resume` keyword in a utxo method) resets the abi set
        state.enabled_methods.put(state.curr, Set()),
      ...state
    }
  }

  // triggers with utxo-context.implements-method(hash)
  action register_method(method: MethodSelector): bool = all {
    action_allowed(RegisterMethod),
    state.curr.is_utxo(),
    state.abi_method_count.get(state.curr) < 255,

    state' = {
      abi_method_count: state.abi_method_count.setBy(state.curr, count => count + 1),
      abi_registrations: state.abi_registrations.setBy(state.curr, methods => methods.append(method)),
      curr_cid_phase: Registering,
      // Set insertion makes repeated registrations semantically idempotent.
      enabled_methods:
        state.enabled_methods.setBy(state.curr, prev => prev.insert(method)),
      ...state
    }
  }

  // triggers on the exit-side of an exported function
  //
  // currently this is applied to every function, but we could split it if we
  // need different semantics
  //
  // A script may move a handle in lane 0 to its caller, which binds it on
  // receive_call_result.
  action return(result: Output[StarstreamValue]): bool = return_resources(result, no_resources)
  action return_resources(result: Output[StarstreamValue], resources: ResourceArguments): bool = all {
    action_allowed(Return),
    valid_value(result.value),
    valid_resources(resources),
    resources.indices().forall(i => i == 0 or resources[i].kind == 0),
    resources[0].kind == 0 or all {
      state.curr.is_coord(),
      has_resource(state.curr, resources[0].kind, resources[0].handle),
    },
    val frame = state.call_stack.last()
    val key = { holder: state.curr, handle: resources[0].handle }
    val ids = if (resources[0].kind == 0) empty_pending_resources
      else empty_pending_resources.replaceAt(0, Some(state.resource_resolver.get(key)))

    val utxo_lifecycle = if (state.curr.is_utxo()) {
      val yield_empty_abi = state.enabled_methods.get(state.curr) == Set()

      val new_lifecycle = if (yield_empty_abi) {
        Consumed
      } else {
        Live
      }

      state.utxo_lifecycle.put(state.curr, new_lifecycle)
    }
    else {
      // presumably we can use the same opcode for utxo and coord return
      state.utxo_lifecycle
    }

    all {
      frame.kind == ProgramCall or frame.kind == ConstructorCall,
      state.effect_local_depth == 0,
      if (frame.kind == ConstructorCall or frame.caller == Coord(0) or
          (match state.curr { | Token(_) => true | _ => false }))
        frame.expected_result == result.value
      else true,
      val returning_to_import = frame.caller != Coord(0)
      state' = {
        curr: frame.caller,
        effect_local_depth: frame.saved_effect_depth,
        call_stack:
          if (returning_to_import)
            state.call_stack.replaceAt(
              state.call_stack.length() - 1,
              { expected_result: result.value, ...frame })
          else state.call_stack.pop_last(),
        utxo_lifecycle: utxo_lifecycle,
        curr_cid_phase:
          if (not(returning_to_import)) Executing
          else if (frame.kind == ConstructorCall) NewResourceHandlePending
          else CallResultPending,
        pending_resources: if (returning_to_import and frame.kind == ProgramCall) ids else empty_pending_resources,
        resource_resolver:
          if (resources[0].kind == 0) state.resource_resolver
          else state.resource_resolver.keys().exclude(Set(key)).mapBy(k => state.resource_resolver.get(k)),
        ...state
      },
    }
  }

  action receive_new_resource_handle(resource: Output[ResourceHandle]): bool = {
    val frame = state.call_stack.last()
    val key = { holder: state.curr, handle: resource.value }
    all {
      action_allowed(ReceiveNewResourceHandle),
      frame.caller == state.curr,
      not(state.resource_resolver.keys().contains(key)),
      state' = {
        instance_stack: state.instance_stack.pop_last(),
        call_stack: state.call_stack.pop_last(),
        resource_resolver: state.resource_resolver.put(key, state.instance_stack.last()),
        curr_cid_phase: frame.saved_phase,
        ...state
      }
    }
  }

  // triggers on a coord making a call to a resource that is associated with
  // a utxo
  action call_method(
    resource: ResourceHandle,
    method: MethodSelector,
    arguments: StarstreamValue
  ): bool = {
    val target = state.resource_resolver.get({
      holder: state.curr,
      handle: resource
    })

    all {
      action_allowed(CallMethod),
      valid_value(arguments),
      // utxos can't call utxos
      state.curr.is_coord(),
      state.resource_resolver.keys().contains({ holder: state.curr, handle: resource }),
      state.enabled_methods.get(target).contains(method),
      state.utxo_lifecycle.get(target) == Live,

      val frame = {
        kind: ProgramCall,
        caller: state.curr,
        expected_arguments: arguments,
        expected_result: UNIT_VALUE,
        expected_identity: Some(method),
        saved_phase: state.curr_cid_phase,
        saved_effect_head: state.effect_head,
        saved_effect_depth: state.effect_local_depth,
      }
      state' = {
        curr: target,
        effect_local_depth: 0,
        instance_stack: state.instance_stack.append(target),
        call_stack: state.call_stack.append(frame),
        curr_cid_phase: CallEnterPending,

        ...state
      }
    }
  }


  action has_method(resource: ResourceHandle, method: MethodSelector, present: Output[bool]): bool = {
    val key = {holder: state.curr, handle: resource}
    all {
      action_allowed(HasMethod),
      state.resource_resolver.keys().contains(key),
      val target = state.resource_resolver.get(key)
      all {
        target.is_utxo(),
        state.enabled_methods.get(target).contains(method) == present.value,
      },
      state' = state,
    }
  }

  // Emitted by the constructor or mint entry of the resource's own contract.
  action declare_type(ty: TypeIdentity): bool = all {
    action_allowed(DeclareType),
    not(state.curr.is_coord()),
    not(state.resource_types.keys().contains(state.curr)),
    state' = { resource_types: state.resource_types.put(state.curr, ty), ...state },
  }

  def has_resource_type(target: CoroutineId, ty: TypeIdentity): bool =
    state.resource_types.keys().contains(target) and state.resource_types.get(target) == ty

  action has_type(resource: ResourceHandle, ty: TypeIdentity, present: Output[bool]): bool = {
    val key = {holder: state.curr, handle: resource}
    all {
      action_allowed(HasType),
      state.resource_resolver.keys().contains(key),
      not(state.resource_resolver.get(key).is_coord()),
      has_resource_type(state.resource_resolver.get(key), ty) == present.value,
      state' = state,
    }
  }

  action downcast(source: ResourceHandle, ty: TypeIdentity, result: ResourceHandle): bool = {
    val key = {holder: state.curr, handle: source}
    all {
      action_allowed(Downcast),
      source == result,
      state.resource_resolver.keys().contains(key),
      not(state.resource_resolver.get(key).is_coord()),
      has_resource_type(state.resource_resolver.get(key), ty),
      state' = state,
    }
  }

  action upcast(source: ResourceHandle, result: ResourceHandle): bool = {
    val key = {holder: state.curr, handle: source}
    all {
      action_allowed(Upcast),
      source == result,
      state.resource_resolver.keys().contains(key),
      not(state.resource_resolver.get(key).is_coord()),
      state' = state,
    }
  }

  // The caller and callback see different handles for the same destination.
  action attach(token: ResourceHandle, destination: ResourceHandle): bool = {
    val receiver = {holder: state.curr, handle: token}
    val dest = {holder: state.curr, handle: destination}
    all {
      action_allowed(CallMethod),
      state.curr.is_coord(),
      state.resource_resolver.keys().contains(receiver),
      state.resource_resolver.keys().contains(dest),
      val target = state.resource_resolver.get(receiver)
      val owner = state.resource_resolver.get(dest)
      all {
        match target { | Token(_) => true | _ => false },
        owner.is_utxo(),
        not(state.token_owners.keys().contains(target)),
        state' = {
          token_owners: state.token_owners.put(target, owner),
          curr: target,
          curr_cid_phase: CallEnterPending,
          effect_local_depth: 0,
          instance_stack: state.instance_stack.append(target),
          call_stack: state.call_stack.append({
            kind: ProgramCall, caller: state.curr, expected_arguments: UNIT_VALUE,
            expected_result: UNIT_VALUE, expected_identity: None, saved_phase: state.curr_cid_phase,
            saved_effect_head: state.effect_head, saved_effect_depth: state.effect_local_depth,
          }),
          ...state
        }
      }
    }
  }

  action enter_attach(destination: ResourceHandle, interface_id: int): bool = {
    val key = {holder: state.curr, handle: destination}
    all {
      action_allowed(EnterCall),
      match state.curr { | Token(_) => true | _ => false },
      state.token_interfaces.get(state.curr) == interface_id,
      not(state.resource_resolver.keys().contains(key)),
      state' = {
        curr_cid_phase: Executing,
        resource_resolver: state.resource_resolver.put(key, state.token_owners.get(state.curr)),
        ...state
      }
    }
  }

  action receive_call_result(result: Output[StarstreamValue]): bool = receive_call_result_resources(result, no_resources)
  action receive_call_result_resources(result: Output[StarstreamValue], resources: ResourceArguments): bool = {
    val frame = state.call_stack.last()
    val ids = state.pending_resources
    all {
      action_allowed(ReceiveCallResult),
      valid_value(result.value),
      valid_resources(resources),
      frame.caller == state.curr,
      frame.expected_result == result.value,
      resources.indices().forall(i => all {
        resources[i].kind == resource_argument_kind(ids[i]),
        resources[i].kind == 0 or not(state.resource_resolver.keys().contains({ holder: state.curr, handle: resources[i].handle })),
      }),
      state' = {
        pending_resources: empty_pending_resources,
        resource_resolver: range(0, RESOURCE_SLOTS).foldl(state.resource_resolver, (bindings, i) =>
          match ids[i] {
            | None => bindings
            | Some(cid) => bindings.put({holder: state.curr, handle: resources[i].handle}, cid)
          }),
        instance_stack: state.instance_stack.pop_last(),
        call_stack: state.call_stack.pop_last(),
        curr: frame.caller,
        curr_cid_phase: frame.saved_phase,
        ...state
      }
    }
  }

  // triggers immediately before entering the body of a called export: a utxo
  // method, an imported coordination script, or the transaction's entry script
  //
  // A UTXO enters with its method selector; a coordinator enters with its script identity.
  action enter_call(identity: EventIdentity, arguments: StarstreamValue): bool = enter_call_resources(identity, arguments, no_resources)
  action enter_call_resources(identity: EventIdentity, arguments: StarstreamValue, resources: ResourceArguments): bool = all {
    valid_value(arguments),
    valid_resources(resources),
    action_allowed(EnterCall),

    state.call_stack.last().kind == ProgramCall,
    state.call_stack.last().expected_arguments == arguments,
    state.call_stack.last().expected_identity == Some(identity),

    val ids = state.pending_resources
    all {
      resources.indices().forall(i => {
        val arg = resources[i]
        val key = { holder: state.curr, handle: arg.handle }
        all {
          arg.kind == resource_argument_kind(ids[i]),
          if (arg.kind == 0) true
          else all {
            not(state.resource_resolver.keys().contains(key)),
            resources.indices().forall(j => j == i or resources[j].kind == 0 or resources[j].handle != arg.handle),
          },
        }
      }),
      state' = {
        curr_cid_phase: Executing,
        pending_resources: empty_pending_resources,
        resource_resolver: range(0, RESOURCE_SLOTS).foldl(state.resource_resolver, (bindings, i) =>
          match ids[i] {
            | None => bindings
            | Some(cid) => bindings.put({holder: state.curr, handle: resources[i].handle}, cid)
          }),
        ...state
      }
    }
  }

  // These three actions correspond to the explicit builtin host calls.
  action push_effect_handler_frame(frame_id: int): bool = all {
    action_allowed(PushEffectHandlerFrame),
    is_u32(frame_id),
    state' = {
      effect_head: Some(state.effect_arena.length()),
      effect_arena: state.effect_arena.append({
        parent: state.effect_head,
        owner: state.curr,
        frame_id: frame_id,
        effects: Set(),
      }),
      effect_local_depth: state.effect_local_depth + 1,
      ...state
    },
  }

  // Only scopes pushed by this invocation may be mutated, so a nonzero local
  // depth is required even when an inherited head has the same owner.
  action add_effect_handler(effect: EffectIdentity): bool = all {
    action_allowed(AddEffectHandler),
    state.effect_local_depth > 0,
    match state.effect_head {
      | Some(id) => {
          val scope = state.effect_arena[id]
          state' = {
            effect_arena: state.effect_arena.replaceAt(
              id,
              {
                effects: scope.effects.insert(effect),
                ...scope
              }
            ),
            ...state
          }
        }
      | None => all { false, state' = state }
    },
  }

  action assert_signed_by(key: int): bool = all {
    action_allowed(AssertSignedBy),
    state.tx_signers.contains(key),
    state' = state,
  }

  action pop_effect_handler_frame: bool = all {
    action_allowed(PopEffectHandlerFrame),
    state.effect_local_depth > 0,
    match state.effect_head {
      | Some(id) => state' = {
          effect_head: state.effect_arena[id].parent,
          effect_local_depth: state.effect_local_depth - 1,
          ...state
        }
      | None => all { false, state' = state }
    },
  }

  // A raise saves the visible head and local depth; search follows parent links.
  action raise_effect(effect: EffectIdentity, arguments: StarstreamValue): bool = all {
    action_allowed(RaiseEffect),
    valid_value(arguments),
    state' = {
      call_stack: state.call_stack.append({
        kind: EffectCall,
        caller: state.curr,
        expected_arguments: arguments,
        expected_result: UNIT_VALUE,
        expected_identity: Some(effect),
        saved_phase: state.curr_cid_phase,
        saved_effect_head: state.effect_head,
        saved_effect_depth: state.effect_local_depth,
      }),
      curr_cid_phase: EffectHandlerPending,
      ...state
    }
  }

  // Internal host search step, not a guest export. A candidate with no matching
  // registration is skipped without calling its instance. A matching candidate
  // must be entered, and its handler always handles the effect.
  action skip_effect_handler: bool = {
    val frame = state.call_stack.last()
    all {
      action_allowed(SkipEffectHandler),
      frame.kind == EffectCall,
      match frame.expected_identity {
        | Some(effect) => match state.effect_head {
            | Some(id) => all {
                not(state.effect_arena[id].effects.contains(effect)),
                state' = { effect_head: state.effect_arena[id].parent, ...state },
              }
            | None => all { false, state' = state }
          }
        | None => all { false, state' = state }
      },
    }
  }


  action enter_effect_handler(frame_id: int, effect: EffectIdentity, arguments: StarstreamValue): bool = {
    val frame = state.call_stack.last()
    all {
      action_allowed(EnterEffectHandler),
      valid_value(arguments),
      frame.kind == EffectCall,
      frame.expected_identity == Some(effect),
      frame.expected_arguments == arguments,
      match state.effect_head {
        | Some(id) => {
            val scope = state.effect_arena[id]
            all {
              scope.effects.contains(effect),
              scope.frame_id == frame_id,
              state' = {
                curr: scope.owner,
                // Excludes both the selected try scope (including sibling with
                // clauses) and every inner scope. A nested try branches from
                // the selected scope's parent.
                effect_head: scope.parent,
                effect_local_depth: 0,
                curr_cid_phase: EffectHandlerExecuting,
                ...state
              }
            }
          }
        | None => all { false, state' = state }
      },
    }
  }

  action exit_effect_handler(result: Output[StarstreamValue]): bool = {
    val frame = state.call_stack.last()
    all {
      action_allowed(ExitEffectHandler),
      valid_value(result.value),
      frame.kind == EffectCall,
      // The handler popped every scope it pushed.
      state.effect_local_depth == 0,
      state' = {
        call_stack: state.call_stack.replaceAt(state.call_stack.length() - 1,
          { expected_result: result.value, ...frame }),
        // Restore the raiser's chain. The pending phase prevents guest code
        // running before the raiser resumes.
        effect_head: frame.saved_effect_head,
        effect_local_depth: frame.saved_effect_depth,
        curr: frame.caller,
        curr_cid_phase: EffectResumePending,
        ...state
      }
    }
  }

  action resume_effect(result: Output[StarstreamValue]): bool = {
    val frame = state.call_stack.last()
    all {
      action_allowed(ResumeEffect),
      valid_value(result.value),
      frame.kind == EffectCall,
      frame.expected_result == result.value,
      state' = {
        call_stack: state.call_stack.pop_last(),
        curr: frame.caller,
        curr_cid_phase: frame.saved_phase,
        ...state
      }
    }
  }

  action execution_complete: bool = all {
    state.tx_phase == Running,
    state.curr.is_coord(),
    state.call_stack.length() == 0,
    state' = state,
  }

  // Derived views are for assertions/exploration only, not stored snapshots.
  // Scope IDs on the chain ending at start, outermost first.
  pure def scope_ids(arena: List[EffectScope], start: Option[int]): List[int] =
    arena.foldl({ cursor: start, ids: List() }, (acc, ignored) =>
      match acc.cursor {
        | Some(id) => { cursor: arena[id].parent, ids: List(id).concat(acc.ids) }
        | None => acc
      }).ids

  // The node reached by following `steps` parent links from start.
  pure def scope_ancestor(arena: List[EffectScope], start: Option[int], steps: int): Option[int] =
    range(0, steps).foldl(start, (cursor, ignored) =>
      match cursor {
        | Some(id) => arena[id].parent
        | None => None
      })

  pure def scope_id_in_arena(arena: List[EffectScope], id: Option[int]): bool =
    match id {
      | Some(i) => 0 <= i and i < arena.length()
      | None => true
    }

  val effect_stack = scope_ids(state.effect_arena, state.effect_head)
    .foldl(List(), (scopes, id) => scopes.append(state.effect_arena[id]))

  // Outside a pending search, effect_head is the current invocation's chain
  // and effect_local_depth counts its own nodes at the top of that chain.
  def effect_head_is_visible_chain: bool =
    state.curr_cid_phase != EffectHandlerPending

  val effect_arena_is_well_formed = all {
    state.effect_arena.indices().forall(i =>
      match state.effect_arena[i].parent {
        | Some(p) => 0 <= p and p < i
        | None => true
      }),
    scope_id_in_arena(state.effect_arena, state.effect_head),
    state.effect_local_depth >= 0,
    state.call_stack.indices().forall(i => all {
      scope_id_in_arena(state.effect_arena, state.call_stack[i].saved_effect_head),
      state.call_stack[i].saved_effect_depth >= 0,
    }),
  }

  // Popping is only guarded by the counter, so it must never exceed the chain.
  val effect_local_depth_fits_chain =
    effect_head_is_visible_chain implies
      state.effect_local_depth <= scope_ids(state.effect_arena, state.effect_head).length()

  val mutable_effect_scopes_belong_to_current =
    effect_head_is_visible_chain implies {
      val ids = scope_ids(state.effect_arena, state.effect_head)
      ids.indices().forall(i =>
        i >= ids.length() - state.effect_local_depth implies
          state.effect_arena[ids[i]].owner == state.curr)
    }

  // Stripping the local scopes of an executing program invocation recovers the
  // head it was entered with, which is also the head its caller resumes with.
  val program_scopes_rest_on_entry_head = {
    val executing = state.curr_cid_phase == Executing or
      state.curr_cid_phase == ConstructorExecuting or
      state.curr_cid_phase == Registering
    (executing and state.call_stack.length() > 0) implies {
      val frame = state.call_stack.last()
      frame.kind != EffectCall implies
        scope_ancestor(state.effect_arena, state.effect_head, state.effect_local_depth) ==
          frame.saved_effect_head
    }
  }

  // Only the top pending effect uses the head as a cursor. Suspended effect
  // calls retain their restoration heads, not independent search cursors.
  val effect_search_is_saved_ancestor =
    if (state.curr_cid_phase != EffectHandlerPending) true
    else if (state.call_stack.length() == 0) false
    else {
      val frame = state.call_stack.last()
      all {
        frame.kind == EffectCall,
        match state.effect_head {
          | Some(id) => scope_ids(state.effect_arena, frame.saved_effect_head).to_set().contains(id)
          | None => true
        },
      }
    }

  // Recover the entry boundary for diagnostics only, by stripping local nodes.
  // No selected-node or entry-head field is needed by the execution actions.
  val executing_handler_has_selected_owner =
    if (state.curr_cid_phase != EffectHandlerExecuting) true
    else if (state.call_stack.length() == 0) false
    else {
      val frame = state.call_stack.last()
      val entry_head = scope_ancestor(state.effect_arena, state.effect_head, state.effect_local_depth)
      all {
        frame.kind == EffectCall,
        scope_ids(state.effect_arena, frame.saved_effect_head).to_set().exists(id => all {
          state.effect_arena[id].parent == entry_head,
          state.effect_arena[id].owner == state.curr,
        }),
      }
    }

  pure def coordinator_allocated(cid: CoroutineId, next_id: int): bool =
    match cid {
      | Coord(id) => 0 <= id and id < next_id
      | Utxo(_) => true
      | Token(_) => true
    }

  val coordinator_ids_are_allocated = all {
    state.next_coordinator_id >= 1,
    coordinator_allocated(state.curr, state.next_coordinator_id),
    state.instance_stack.indices().forall(i =>
      coordinator_allocated(state.instance_stack[i], state.next_coordinator_id)),
    state.call_stack.indices().forall(i =>
      coordinator_allocated(state.call_stack[i].caller, state.next_coordinator_id)),
  }

  val coordinator_scan_is_bounded =
    1 <= state.next_coordinator_to_finalize and state.next_coordinator_to_finalize <= state.next_coordinator_id

  // A coordinator runs only between its call and the matching receive, so its
  // trace is complete once it leaves the instance stack. Handlers run as the
  // owner of a visible scope, which is still a live invocation.
  val running_coroutine_is_live =
    state.call_stack.length() > 0 implies
      state.instance_stack.indices().exists(i => state.instance_stack[i] == state.curr)

  val visible_scope_owners_are_live =
    scope_ids(state.effect_arena, state.effect_head).to_set().forall(id =>
      state.instance_stack.indices().exists(i =>
        state.instance_stack[i] == state.effect_arena[id].owner))

  // Each invocation is a distinct instance: no coordinator is re-entered.
  val coordinator_instances_are_fresh =
    state.instance_stack.indices().forall(i => state.instance_stack.indices().forall(j =>
      (i != j and state.instance_stack[i].is_coord()) implies
        state.instance_stack[i] != state.instance_stack[j]))

  val coord_stack =
    state.curr.is_utxo() implies state.call_stack.length() > 1

  // The scalar count mirrors the circuit's RAM counter; it is redundant here.
  val abi_method_count_matches_registrations = all {
    state.abi_method_count.keys() == state.abi_registrations.keys(),
    state.abi_method_count.keys().forall(u => all {
      state.abi_method_count.get(u) == state.abi_registrations.get(u).length(),
      state.abi_method_count.get(u) >= 0,
      state.abi_method_count.get(u) <= 255,
    }),
  }

  // Once execution ends, the ABI count determines which UTXOs survive.
  val completed_lifecycle_matches_abi_count =
    (state.tx_phase != Loading and state.call_stack.length() == 0) implies
      state.utxo_lifecycle.keys().forall(u =>
        (state.utxo_lifecycle.get(u) == Live) == (state.abi_method_count.get(u) > 0)
      )

  val consumed_utxos_have_no_methods =
    state.utxo_lifecycle.keys().forall(u =>
      state.utxo_lifecycle.get(u) == Consumed
        implies state.enabled_methods.get(u).is_empty_set()
    )
}
