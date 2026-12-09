// Generate consistent transactions: inputs are chosen up front, outputs are
// synthesized when execution ends. Only that boundary step is sim-specific;
// fixed-statement rejection tests use the unchanged core spec.
module starstream_sim_core {
  import starstream.* from "./starstream"
  export starstream.*
  import utils.* from "./utils"

  const SIM_IDENTITIES: Set[EventIdentity]
  const SIM_VALUES: Set[StarstreamValue]
  const SIM_RESOURCE_HANDLES: Set[ResourceHandle]
  const SIM_MAX_UTXOS: int
  const SIM_MAX_METHODS: int
  const SIM_MAX_INPUTS: int
  const SIM_ABIS: Set[List[MethodSelector]]
  pure val SIM_INPUTS = SIM_VALUES.map(storage =>
    SIM_ABIS.map(methods => { storage: storage, methods: methods })).flatten()

  def last_input_loaded: bool = if (state.next_utxo_id == 0) true else
    state.abi_method_count.get(Utxo(state.next_utxo_id - 1)) ==
      state.tx_inputs[state.next_utxo_id - 1].methods.length()

  action simulate_set_storage: bool = all {
    last_input_loaded,
    state.next_utxo_id < state.tx_inputs.length(),
    nondet ty = SIM_IDENTITIES.oneOf()
    set_storage(ty, state.tx_inputs[state.next_utxo_id].storage),
  }

  action simulate_preload_method: bool = all {
    state.next_utxo_id > 0,
    not(last_input_loaded),
    preload_method(state.tx_inputs[state.next_utxo_id - 1].methods[
      state.abi_method_count.get(Utxo(state.next_utxo_id - 1))]),
  }

  // Sim-only statement installation; it leaves the core phase unchanged.
  action simulate_install_outputs: bool = all {
    not(outputs_installed),
    state.tx_phase == Running,
    state.call_stack.length() == 0,
    // Apalache requires a constant domain for this function-set choice.
    nondet storages = 0.to(SIM_MAX_UTXOS - 1).setOfMaps(SIM_VALUES).oneOf()
    state' = {
      tx_outputs: range(0, SIM_MAX_UTXOS).foldl(List(), (outputs, id) =>
        if (id >= state.next_utxo_id) outputs
        else if (state.utxo_lifecycle.get(Utxo(id)) == Live)
          outputs.append({ utxo: id, storage: storages.get(id),
            methods: state.abi_registrations.get(Utxo(id)) })
        else outputs),
      ...state
    },
    outputs_installed' = true,
  }

  action simulate_get_storage: bool = all {
    state.outputs_seen < state.tx_outputs.length(),
    get_storage({ value: state.tx_outputs[state.outputs_seen].storage }),
  }

  action simulate_read_abi: bool = all {
    state.abi_read_remaining > 0,
    read_abi(state.tx_outputs[state.outputs_seen - 1].methods[state.abi_read_ordinal]),
  }

  action simulate_call_coordinator: bool = all {
    state.next_coordinator_id < 5,
    nondet script = SIM_IDENTITIES.oneOf()
    nondet arguments = SIM_VALUES.oneOf()
    call_coordinator(script, arguments),
  }

  action simulate_begin_execution: bool =
    match state.tx_entry {
      | Some(entry) => begin_execution_resources(entry.script, entry.arguments, entry.resource_ids)
      | None => all { false, state' = state }
    }

  action simulate_new_utxo: bool = all {
    state.next_utxo_id < SIM_MAX_UTXOS,
    // Not named `constructor`: Quint's trace output cannot hold that key.
    nondet identity = SIM_IDENTITIES.oneOf()
    nondet arguments = SIM_VALUES.oneOf()
    new_utxo(identity, arguments),
  }

  action simulate_receive_new_resource_handle: bool = {
    nondet resource = SIM_RESOURCE_HANDLES.oneOf()
    receive_new_resource_handle({ value: resource })
  }

  action simulate_register_method: bool = all {
    state.curr.is_utxo(),
    state.abi_method_count.get(state.curr) < SIM_MAX_METHODS,
    nondet method = SIM_IDENTITIES.oneOf()
    register_method(method),
  }

  action simulate_enter_constructor: bool = {
    val expected_arguments =
      if (state.call_stack.length() == 0)
        UNIT_VALUE
      else
        state.call_stack.last().expected_arguments

    nondet arguments = Set(expected_arguments).oneOf()
    // The pending frame fixes the identity too; a mismatch is never enabled.
    match (if (state.call_stack.length() == 0) None else state.call_stack.last().expected_identity) {
      | Some(identity) => enter_constructor(identity, arguments)
      | None => all { false, state' = state }
    }
  }

  action simulate_has_method: bool = {
    nondet key = state.resource_resolver.keys().filter(k =>
      k.holder == state.curr and state.resource_resolver.get(k).is_utxo()).oneOf()
    val target = state.resource_resolver.get(key)
    nondet method = SIM_IDENTITIES.oneOf()
    has_method(key.handle, method, { value: state.enabled_methods.get(target).contains(method) })
  }

  action simulate_declare_type: bool = {
    nondet ty = SIM_IDENTITIES.oneOf()
    declare_type(ty)
  }

  action simulate_has_type: bool = {
    nondet key = state.resource_resolver.keys().filter(k => k.holder == state.curr).oneOf()
    nondet ty = SIM_IDENTITIES.oneOf()
    has_type(key.handle, ty, { value: has_resource_type(state.resource_resolver.get(key), ty) })
  }

  action simulate_downcast: bool = {
    nondet key = state.resource_resolver.keys().filter(k => k.holder == state.curr).oneOf()
    nondet ty = SIM_IDENTITIES.oneOf()
    downcast(key.handle, ty, key.handle)
  }

  action simulate_call_method: bool = {
    val callable_resources = state.resource_resolver.keys().filter(key =>
      key.holder == state.curr
        and state.utxo_lifecycle.get(state.resource_resolver.get(key)) == Live
    )
    nondet key = callable_resources.oneOf()
    val target = state.resource_resolver.get(key)
    nondet method = state.enabled_methods.get(target).oneOf()
    nondet arguments = SIM_VALUES.oneOf()
    call_method(key.handle, method, arguments)
  }

  action simulate_receive_call_result: bool = {
    nondet result = SIM_VALUES.oneOf()
    receive_call_result({ value: result })
  }

  action simulate_return: bool = {
    val expected_result =
      if (state.call_stack.length() == 0)
        UNIT_VALUE
      else
        state.call_stack.last().expected_result

    nondet result = Set(expected_result).oneOf()
    return({ value: result })
  }

  action simulate_enter_call: bool = {
    val expected_arguments =
      if (state.call_stack.length() == 0)
        UNIT_VALUE
      else
        state.call_stack.last().expected_arguments

    nondet arguments = Set(expected_arguments).oneOf()
    nondet identity = SIM_IDENTITIES.oneOf()
    nondet handles = 0.to(RESOURCE_SLOTS - 1).setOfMaps(SIM_RESOURCE_HANDLES).oneOf()
    val resources = range(0, RESOURCE_SLOTS).foldl(List(), (args, i) => args.append({
      kind: resource_argument_kind(state.pending_resources[i]),
      handle: if (state.pending_resources[i] == None) 0 else handles.get(i),
    }))
    enter_call_resources(identity, arguments, resources)
  }

  // Bounded exploration of the explicit effect scopes. The scope limit bounds
  // live registrations; the call-frame limit also bounds recursive raises.
  action simulate_push_effect_handler_frame: bool = all {
    effect_stack.length() < 4,
    nondet frame_id = 0.to(3).oneOf()
    push_effect_handler_frame(frame_id),
  }

  action simulate_add_effect_handler: bool = {
    nondet effect = SIM_IDENTITIES.oneOf()
    add_effect_handler(effect)
  }

  action simulate_raise_effect: bool = all {
    state.call_stack.length() < 10,
    nondet effect = SIM_IDENTITIES.oneOf()
    nondet arguments = SIM_VALUES.oneOf()
    raise_effect(effect, arguments),
  }

  action simulate_skip_effect_handler: bool = skip_effect_handler

  action simulate_enter_effect_handler: bool = all {
    state.call_stack.length() > 0,
    val frame = state.call_stack.last()
    match state.effect_head {
      | Some(id) =>
          match frame.expected_identity {
            | Some(effect) => enter_effect_handler(
                state.effect_arena[id].frame_id, effect, frame.expected_arguments)
            | None => all { false, state' = state }
          }
      | None => all { false, state' = state }
    },
  }

  action simulate_exit_effect_handler: bool = {
    nondet result = SIM_VALUES.oneOf()
    exit_effect_handler({ value: result })
  }

  action simulate_resume_effect: bool = all {
    state.call_stack.length() > 0,
    resume_effect({ value: state.call_stack.last().expected_result }),
  }

  // ghost variable used to verify transition invariants using next() inside
  // always() seems to not be well supported by the quint tla generation (orKeep
  // wants a non temporal action, so nesting doesn't work)
  var prev_lifecycle: CoroutineId -> UtxoLifecycle
  var prev_tx_phase: TxPhase
  var outputs_installed: bool

  // Choose one enabled semantic event at each simulated transition.
  action step: bool = all {
    prev_lifecycle' = state.utxo_lifecycle,
    prev_tx_phase' = state.tx_phase,
    any {
      simulate_install_outputs,
      all {
        outputs_installed' = outputs_installed,
        match state.tx_phase {
          | Loading => any {
              simulate_set_storage,
              simulate_preload_method,
              all { last_input_loaded, simulate_begin_execution },
            }
          | Running => any {
              execution_step,
              all { outputs_installed,
                any { simulate_get_storage, simulate_read_abi, skip_consumed, finalize_coordinator, finish_transaction } },
            }
          | Finished => transaction_complete
        },
      },
    },
  }

  action execution_step: bool = any {
      simulate_call_coordinator,
      simulate_new_utxo,
      simulate_receive_new_resource_handle,
      simulate_enter_constructor,
      yield_begin,
      simulate_register_method,
      simulate_return,
      simulate_has_method,
      simulate_declare_type,
      simulate_has_type,
      simulate_downcast,
      simulate_call_method,
      simulate_receive_call_result,
      simulate_enter_call,
      simulate_push_effect_handler_frame,
      simulate_add_effect_handler,
      pop_effect_handler_frame,
      simulate_raise_effect,
      simulate_skip_effect_handler,
      simulate_enter_effect_handler,
      simulate_exit_effect_handler,
      simulate_resume_effect,
  }

  action init = {
    nondet input_count = 0.to(SIM_MAX_INPUTS).oneOf()
    // Constant-size domain keeps this choice compatible with Apalache.
    nondet candidates = 0.to(SIM_MAX_INPUTS - 1).setOfMaps(SIM_INPUTS).oneOf()
    val inputs = range(0, SIM_MAX_INPUTS).foldl(List(), (inputs, i) =>
      if (i < input_count) inputs.append(candidates.get(i)) else inputs)
    nondet script = SIM_IDENTITIES.oneOf()
    nondet arguments = SIM_VALUES.oneOf()
    val resources = range(0, RESOURCE_SLOTS).foldl(List(), (acc, i) =>
      if (i < input_count) acc.append(Utxo(i)) else acc)
    val fresh_state = new_transaction({ script: script, arguments: arguments, resource_ids: entry_resource_ids(resources) }, inputs, List())
    all {
      state' = fresh_state,
      prev_lifecycle' = fresh_state.utxo_lifecycle,
      prev_tx_phase' = fresh_state.tx_phase,
      outputs_installed' = false,
    }
  }

  // transition invariant
  val cannot_return_to_loading =
    prev_tx_phase != Loading implies state.tx_phase != Loading

  // transition invariant
  val consumed_utxo_stays_consumed =
    prev_lifecycle.keys().forall(u =>
        prev_lifecycle.get(u) == Consumed
          implies state.utxo_lifecycle.get(u) == Consumed
    )

  val has_called_coordinator = state.next_coordinator_id > 2
  val has_nested_coordinator = state.instance_stack.indices().filter(i =>
    state.instance_stack[i].is_coord()).size() > 2

  val has_effect_scope = effect_stack.length() > 0
  val is_handling_effect = state.curr_cid_phase == EffectHandlerExecuting
  val has_nested_effect = state.call_stack.indices().filter(i =>
    state.call_stack[i].kind == EffectCall).size() >= 2
  val handling_outer_coroutine = state.curr_cid_phase == EffectHandlerExecuting and
    state.instance_stack.length() > 0 and state.curr != state.instance_stack.last()

  val tx_finished = state.tx_phase == Finished
  val has_loaded_input = state.next_utxo_id > 0 and state.tx_inputs.length() > 0
  val has_exported_abi = state.abi_read_ordinal > 0
  val finished_without_inputs = tx_finished and state.tx_inputs.length() == 0
  val finished_with_new_output = tx_finished and state.tx_outputs.indices().exists(i =>
    state.tx_outputs[i].utxo >= state.tx_inputs.length())
  val finished_outputs_match_live_utxos = state.tx_phase == Finished implies
    state.outputs_seen == state.utxo_lifecycle.keys().filter(u => state.utxo_lifecycle.get(u) == Live).size()

  // Reachability witnesses make it visible when random exploration stops
  // exercising an important part of the protocol.
  val has_bound_resource = state.resource_resolver.keys().size() > 0

  val has_yielded_utxo =
    state.enabled_methods.keys().contains(state.curr)

  val has_dead_utxo = state.utxo_lifecycle.keys().exists(cid =>
    state.utxo_lifecycle.get(cid) == Consumed
  )

}
