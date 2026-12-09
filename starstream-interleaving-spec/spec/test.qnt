module replay_trace {
  import starstream.* from "./starstream"
  import utils.* from "./utils"

  pure val ENTRY = "entry"
  pure val CTOR = "constructor"
  pure val INPUT_TYPE = "input type"
  pure val TOKEN_TYPE = "token type"
  pure val UTXO_TYPE = "utxo type"
  pure val TX_ENTRY = { script: ENTRY, arguments: UNIT_VALUE, resource_ids: entry_resource_ids(List()) }
  pure val UTXO_ENTRY = {resource_ids: entry_resource_ids(List(Utxo(0))), ...TX_ENTRY}
  pure val PAYMENT_ENTRY = {resource_ids: entry_resource_ids(List(Utxo(0), Token(0))), ...TX_ENTRY}
  run enter_utxo(handle: int): bool = begin_execution_resources(ENTRY, UNIT_VALUE, UTXO_ENTRY.resource_ids)
    .then(enter_call_resources(ENTRY, UNIT_VALUE, no_resources.replaceAt(0,{kind:1,handle:handle})))
  run enter_payment = begin_execution_resources(ENTRY, UNIT_VALUE, PAYMENT_ENTRY.resource_ids)
    .then(enter_call_resources(ENTRY, UNIT_VALUE, no_resources.replaceAt(0,{kind:1,handle:7}).replaceAt(1,{kind:2,handle:8})))
  action fresh = { state' = new_tx }
  // The transaction context calls the entry script, which then enters its body.
  run enter_root = begin_execution(ENTRY, UNIT_VALUE).then(enter_call(ENTRY, UNIT_VALUE))
  // Execution-only tests start inside the entry script, with no inputs.
  run init = fresh.then(enter_root)

  def method = "0000000000000001000000000000000100000000000000010000000000000001";
  def other_method = "0000000000000002000000000000000100000000000000010000000000000001";

  action init_transaction = { state' = new_transaction(UTXO_ENTRY,
    List({ storage: UNIT_VALUE, methods: List(method) }),
    List({ utxo: 0, storage: UNIT_VALUE, methods: List(method) })) }

  run test_entry_binds_loaded_resources = init_transaction
    .then({ state' = { tx_entry: Some(PAYMENT_ENTRY), input_tokens: List({owner: 0, storage: UNIT_VALUE}), ...state } })
    .then(set_storage(INPUT_TYPE, UNIT_VALUE))
    .then(preload_method(method))
    .then(set_token_storage(TOKEN_TYPE, UNIT_VALUE, 0))
    .then(enter_payment)
    .then(all {
      assert(state.resource_resolver.get({holder: ENTRY_COORDINATOR, handle: 7}) == Utxo(0)),
      assert(state.resource_resolver.get({holder: ENTRY_COORDINATOR, handle: 8}) == Token(0)),
      state' = state,
    })

  run detached_payment = fresh
    .then(set_token_storage(TOKEN_TYPE, UNIT_VALUE, 3))
    .then(begin_execution_resources(ENTRY, UNIT_VALUE, entry_resource_ids(List(Token(0)))))
    .then(enter_call_resources(ENTRY, UNIT_VALUE, no_resources.replaceAt(0,{kind:2, handle:8})))
    .then(new_utxo(CTOR, UNIT_VALUE))
    .then(enter_constructor(CTOR, UNIT_VALUE))
    .then(register_method(method))
    .then(return({ value: UNIT_VALUE }))
    .then(receive_new_resource_handle({ value: 7 }))
    .then(upcast(7, 7))
    .then(attach(8, 7))

  run test_attach_binds_owner_across_callback = detached_payment
    .then(enter_attach(42, 3))
    .then(all {
      assert(state.token_owners.get(Token(0)) == Utxo(0)),
      assert(state.resource_resolver.get({holder: Token(0), handle: 42}) == Utxo(0)),
      state' = state,
    })
    .then(return({value: UNIT_VALUE}))
    .then(receive_call_result({value: UNIT_VALUE}))
    .then(attach(8, 7).fail())

  run test_attach_callback_cannot_return_its_destination = detached_payment
    .then(enter_attach(42, 3))
    .then(return_resources({value: UNIT_VALUE}, no_resources.replaceAt(0, {kind: 1, handle: 42})).fail())

  run test_attach_rejects_a_different_token_interface = detached_payment
    .then(enter_attach(42, 4).fail())

  pure val TOKEN_ARGUMENT = no_resources.replaceAt(0, {kind: 2, handle: 8})
  run entered_with_token = fresh
    .then(set_token_storage(TOKEN_TYPE, UNIT_VALUE, 3))
    .then(begin_execution_resources(ENTRY, UNIT_VALUE, entry_resource_ids(List(Token(0)))))
    .then(enter_call_resources(ENTRY, UNIT_VALUE, TOKEN_ARGUMENT))

  run test_coordinator_call_moves_handles = entered_with_token
    .then(call_coordinator_resources("callee", UNIT_VALUE, TOKEN_ARGUMENT))
    .then(enter_call_resources("callee", UNIT_VALUE, TOKEN_ARGUMENT))
    .then(all {
      assert(state.resource_resolver.get({holder: Coord(2), handle: 8}) == Token(0)),
      assert(not(state.resource_resolver.keys().contains({holder: ENTRY_COORDINATOR, handle: 8}))),
      state' = state,
    })
    .then(return({ value: UNIT_VALUE }))
    .then(receive_call_result({ value: UNIT_VALUE }))
    .then(new_utxo(CTOR, UNIT_VALUE))
    .then(enter_constructor(CTOR, UNIT_VALUE))
    .then(return({ value: UNIT_VALUE }))
    .then(receive_new_resource_handle({ value: 8 }))

  run test_coordinator_call_rejects_a_repeated_handle = entered_with_token
    .then(call_coordinator_resources("callee", UNIT_VALUE, TOKEN_ARGUMENT.replaceAt(1, {kind: 2, handle: 8})).fail())

  pure val CALLEE_TOKEN = no_resources.replaceAt(0, {kind: 2, handle: 3})
  run returned_token = entered_with_token
    .then(call_coordinator_resources("callee", UNIT_VALUE, TOKEN_ARGUMENT))
    .then(enter_call_resources("callee", UNIT_VALUE, CALLEE_TOKEN))
    .then(return_resources({ value: UNIT_VALUE }, CALLEE_TOKEN))

  run test_script_return_moves_a_handle_to_the_caller = returned_token
    .then(receive_call_result_resources({ value: UNIT_VALUE }, no_resources.replaceAt(0, {kind: 2, handle: 5})))
    .then(all {
      assert(state.resource_resolver.get({holder: ENTRY_COORDINATOR, handle: 5}) == Token(0)),
      assert(not(state.resource_resolver.keys().contains({holder: Coord(2), handle: 3}))),
      state' = state,
    })
    .then(call_coordinator_resources("callee", UNIT_VALUE, no_resources.replaceAt(0, {kind: 2, handle: 5})))

  run test_script_return_requires_the_caller_to_bind_the_handle = returned_token
    .then(receive_call_result({ value: UNIT_VALUE }).fail())

  run test_attach_requires_detach_for_a_ledger_input = init_transaction
    .then({ state' = {tx_entry: Some(PAYMENT_ENTRY), input_tokens: List({owner: 0, storage: UNIT_VALUE}), ...state} })
    .then(set_storage(INPUT_TYPE, UNIT_VALUE))
    .then(preload_method(method))
    .then(set_token_storage(TOKEN_TYPE, UNIT_VALUE, 3))
    .then(enter_payment)
    .then(attach(8, 7).fail())

  run test_storage_roundtrip = init_transaction
    .then(set_storage(INPUT_TYPE, UNIT_VALUE))
    .then(preload_method(method))
    .then(enter_utxo(0))
    .then(return({ value: UNIT_VALUE }))
    .then(get_storage({ value: UNIT_VALUE }))
    .then(read_abi(method))
    .then(finalize_coordinator)
    .then(finish_transaction)
    .then(transaction_complete)

  run before_token_getter = init_transaction
    .then({ state' = {
      tx_entry: Some(PAYMENT_ENTRY), input_tokens: List({owner: 0, storage: UNIT_VALUE}),
      output_tokens: List({token: 0, owner: 0, storage: UNIT_VALUE}), ...state } })
    .then(set_storage(INPUT_TYPE, UNIT_VALUE))
    .then(preload_method(method))
    .then(set_token_storage(TOKEN_TYPE, UNIT_VALUE, 3))
    .then(enter_payment)
    .then(return({ value: UNIT_VALUE }))
    .then(get_storage({ value: UNIT_VALUE }))
    .then(read_abi(method))

  run test_mint_after_input_token = init_transaction
    .then({ state' = {
      tx_entry: Some(PAYMENT_ENTRY), input_tokens: List({owner: 0, storage: UNIT_VALUE}),
      output_tokens: List({token: 0, owner: 0, storage: UNIT_VALUE},
                          {token: 1, owner: 0, storage: UNIT_VALUE}), ...state } })
    .then(set_storage(INPUT_TYPE, UNIT_VALUE))
    .then(preload_method(method))
    .then(set_token_storage(TOKEN_TYPE, UNIT_VALUE, 3))
    .then(enter_payment)
    .then(mint(CTOR, UNIT_VALUE))
    .then(enter_mint(CTOR, UNIT_VALUE, 5))
    .then(return({value: UNIT_VALUE}))
    .then(receive_new_resource_handle({value: 9}))
    .then(attach(9, 7))
    .then(enter_attach(42, 5))
    .then(return({value: UNIT_VALUE}))
    .then(receive_call_result({value: UNIT_VALUE}))
    .then(return({value: UNIT_VALUE}))
    .then(get_storage({value: UNIT_VALUE}))
    .then(read_abi(method))
    .then(get_token_storage(3, {value: UNIT_VALUE}))
    .then(get_token_storage(5, {value: UNIT_VALUE}))
    .then(finalize_coordinator)
    .then(finish_transaction)
    .then(transaction_complete)

  run test_token_getter_finalizes_attached_token = before_token_getter
    .then(get_token_storage(3, { value: UNIT_VALUE }))
    .then(finalize_coordinator)
    .then(finish_transaction)
    .then(transaction_complete)

  run test_token_getter_rejects_missing_owner = before_token_getter
    .then({ state' = { token_owners: Map(), ...state } })
    .then(get_token_storage(3, { value: UNIT_VALUE }).fail())

  run test_token_getter_rejects_wrong_owner = before_token_getter
    .then({ state' = { output_tokens: List({token: 0, owner: 1, storage: UNIT_VALUE}), ...state } })
    .then(get_token_storage(3, { value: UNIT_VALUE }).fail())

  run test_token_getter_rejects_wrong_interface = before_token_getter
    .then(get_token_storage(4, { value: UNIT_VALUE }).fail())

  run test_token_getter_rejects_wrong_storage = before_token_getter
    .then(get_token_storage(3, { value: List(1, 0, 0, 0) }).fail())

  action check_abi_count: bool = all {
    assert(abi_method_count_matches_registrations),
    state' = state,
  }

  action init_empty_transaction = { state' = new_transaction(TX_ENTRY, List(), List()) }

  run test_has_method_tracks_input_abi_across_yield = init_transaction
    .then(set_storage(INPUT_TYPE, UNIT_VALUE))
    .then(preload_method(method))
    .then(enter_utxo(0))
    .then(has_method(0, method, { value: true }))
    .then(has_method(0, other_method, { value: false }))
    .then(call_method(0, method, UNIT_VALUE))
    .then(enter_call(method, UNIT_VALUE))
    .then(yield_begin)
    .then(register_method(other_method))
    .then(return({value: UNIT_VALUE}))
    .then(receive_call_result({value: UNIT_VALUE}))
    .then(has_method(0, method, { value: false }))
    .then(has_method(0, other_method, { value: true }))
    .then(has_method(0, method, { value: true }).fail())

  run constructing_utxo = init
    .then(new_utxo(CTOR, UNIT_VALUE))
    .then(enter_constructor(CTOR, UNIT_VALUE))
    .then(declare_type(UTXO_TYPE))

  run test_type_cannot_be_redeclared = constructing_utxo
    .then(declare_type(UTXO_TYPE).fail())

  run declared_utxo = constructing_utxo
    .then(return({ value: UNIT_VALUE }))
    .then(receive_new_resource_handle({ value: 7 }))

  run test_has_type_reports_the_declared_type = declared_utxo
    .then(has_type(7, UTXO_TYPE, { value: true }))
    .then(has_type(7, INPUT_TYPE, { value: false }))
    .then(has_type(7, INPUT_TYPE, { value: true }).fail())

  run test_downcast_requires_the_declared_type = declared_utxo
    .then(upcast(7, 7))
    .then(downcast(7, UTXO_TYPE, 7))
    .then(downcast(7, INPUT_TYPE, 7).fail())

  run test_constructor_cannot_rebind_even_consumed_resource = init
    .then(new_utxo(CTOR, UNIT_VALUE))
    .then(enter_constructor(CTOR, UNIT_VALUE))
    .then(return({ value: UNIT_VALUE }))
    .then(receive_new_resource_handle({ value: 0 }))
    .then(new_utxo(CTOR, UNIT_VALUE))
    .then(enter_constructor(CTOR, UNIT_VALUE))
    .then(return({ value: UNIT_VALUE }))
    .then(receive_new_resource_handle({ value: 0 }).fail())

  run test_constructor_cannot_rebind_input = init_transaction
    .then(set_storage(INPUT_TYPE, UNIT_VALUE))
    .then(preload_method(method))
    .then(enter_utxo(0))
    .then(new_utxo(CTOR, UNIT_VALUE))
    .then(enter_constructor(CTOR, UNIT_VALUE))
    .then(return({ value: UNIT_VALUE }))
    .then(receive_new_resource_handle({ value: 0 }).fail())

  run test_input_cannot_rebind_input = {
    val input = { storage: UNIT_VALUE, methods: List(method) }
    val initial = new_transaction({resource_ids: entry_resource_ids(List(Utxo(0), Utxo(1))), ...TX_ENTRY}, List(input, input), List())
    { state' = initial }
      .then(set_storage(INPUT_TYPE, UNIT_VALUE))
      .then(preload_method(method))
      .then(set_storage(INPUT_TYPE, UNIT_VALUE))
      .then(preload_method(method))
      .then(begin_execution_resources(ENTRY, UNIT_VALUE, entry_resource_ids(List(Utxo(0), Utxo(1)))))
      .then(enter_call_resources(ENTRY, UNIT_VALUE, no_resources.replaceAt(0,{kind:1,handle:0}).replaceAt(1,{kind:1,handle:0})))
      .fail()
  }

  run test_coordinator_finalization_required = init_empty_transaction
    .then(enter_root)
    .then(return({ value: UNIT_VALUE }))
    .then(finish_transaction)
    .fail()

  run test_coordinator_finalization_only_once = init_empty_transaction
    .then(enter_root)
    .then(return({ value: UNIT_VALUE }))
    .then(finalize_coordinator)
    .then(finalize_coordinator)
    .fail()

  run test_coordinator_finalization_before_entry = init_empty_transaction
    .then(finalize_coordinator.fail())

  run test_coordinator_finalization_after_execution = init_empty_transaction
    .then(enter_root)
    .then(finalize_coordinator.fail())

  run test_return_requires_entry = fresh.then(return({ value: UNIT_VALUE }).fail())
  run test_call_requires_entry = fresh.then(new_utxo(CTOR, UNIT_VALUE).fail())
  run test_enter_requires_entry = fresh.then(enter_call(ENTRY, UNIT_VALUE).fail())

  run test_entry_runs_once = init
    .then(begin_execution(ENTRY, UNIT_VALUE).fail())

  run test_entry_script_must_match_statement = fresh
    .then(begin_execution(ENTRY, UNIT_VALUE))
    .then(enter_call(method, UNIT_VALUE).fail())

  run test_entry_arguments_must_match_statement = fresh
    .then(begin_execution(ENTRY, List(1, 2, 3, 4)))
    .then(enter_call(ENTRY, UNIT_VALUE).fail())

  run test_entry_arguments_are_bound = fresh
    .then(begin_execution(ENTRY, List(1, 2, 3, 4)))
    .then(enter_call(ENTRY, List(1, 2, 3, 4)))
    .then(return({ value: UNIT_VALUE }))
    .then(execution_complete)

  run test_entry_script_is_bound_by_statement = init_empty_transaction
    .then(begin_execution(method, UNIT_VALUE).fail())

  run test_entry_arguments_are_bound_by_statement = init_empty_transaction
    .then(begin_execution(ENTRY, List(1, 2, 3, 4)).fail())

  run test_entry_body_requires_enter = fresh
    .then(begin_execution(ENTRY, UNIT_VALUE))
    .then(new_utxo(CTOR, UNIT_VALUE).fail())

  run test_entry_return_requires_enter = fresh
    .then(begin_execution(ENTRY, UNIT_VALUE))
    .then(return({ value: UNIT_VALUE }).fail())

  run test_coordinator_finalization_after_utxos = init_transaction
    .then(set_storage(INPUT_TYPE, UNIT_VALUE))
    .then(preload_method(method))
    .then(enter_utxo(0))
    .then(return({ value: UNIT_VALUE }))
    .then(finalize_coordinator)
    .fail()

  run test_coordinator_finalization_after_abis = init_transaction
    .then(set_storage(INPUT_TYPE, UNIT_VALUE))
    .then(preload_method(method))
    .then(enter_utxo(0))
    .then(return({ value: UNIT_VALUE }))
    .then(get_storage({ value: UNIT_VALUE }))
    .then(finalize_coordinator)
    .fail()

  run test_abi_count_tracks_duplicates_and_reset = init_transaction
    .then(check_abi_count)
    .then(set_storage(INPUT_TYPE, UNIT_VALUE))
    .then(check_abi_count)
    .then(preload_method(method))
    .then(preload_method(method))
    .then(check_abi_count)
    .then(enter_utxo(0))
    .then(call_method(0, method, UNIT_VALUE))
    .then(enter_call(method, UNIT_VALUE))
    .then(yield_begin)
    .then(check_abi_count)
    .then(register_method(other_method))
    .then(register_method(other_method))
    .then(check_abi_count)

  action init_abi_sequence(methods: List[MethodSelector]): bool = {
    init_abi_sequences(methods, methods)
  }

  run test_missing_output_abi_read_fails = init_transaction
    .then(set_storage(INPUT_TYPE, UNIT_VALUE))
    .then(preload_method(method))
    .then(enter_utxo(0))
    .then(return({ value: UNIT_VALUE }))
    .then(get_storage({ value: UNIT_VALUE }))
    .then(finish_transaction)
    .fail()

  run test_extra_output_abi_read_fails = init_transaction
    .then(set_storage(INPUT_TYPE, UNIT_VALUE))
    .then(preload_method(method))
    .then(enter_utxo(0))
    .then(return({ value: UNIT_VALUE }))
    .then(get_storage({ value: UNIT_VALUE }))
    .then(read_abi(method))
    .then(read_abi(method))
    .fail()

  run test_output_abi_order_fails = init_abi_sequences(List(method, other_method), List(other_method, method))
    .then(set_storage(INPUT_TYPE, UNIT_VALUE))
    .then(preload_method(method))
    .then(preload_method(other_method))
    .then(enter_utxo(0))
    .then(return({ value: UNIT_VALUE }))
    .then(get_storage({ value: UNIT_VALUE }))
    .then(read_abi(other_method))
    .fail()

  action init_abi_sequences(inputs: List[MethodSelector], outputs: List[MethodSelector]): bool = {
    state' = new_transaction(UTXO_ENTRY,
      List({ storage: UNIT_VALUE, methods: inputs }),
      List({ utxo: 0, storage: UNIT_VALUE, methods: outputs }))
  }

  run test_preload_count_bound = init_transaction
    .then(set_storage(INPUT_TYPE, UNIT_VALUE))
    .then(255.reps(i => preload_method(method)))
    .then(all { assert(state.abi_method_count.get(Utxo(0)) == 255), state' = state })
    .then(preload_method(method).fail())

  run test_registration_count_bound_and_reset = init_transaction
    .then(set_storage(INPUT_TYPE, UNIT_VALUE))
    .then(255.reps(i => preload_method(method)))
    .then(enter_utxo(0))
    .then(call_method(0, method, UNIT_VALUE))
    .then(enter_call(method, UNIT_VALUE))
    .then(yield_begin)
    .then(all { assert(state.abi_method_count.get(Utxo(0)) == 0), state' = state })
    .then(255.reps(i => register_method(method)))
    .then(all { assert(state.abi_method_count.get(Utxo(0)) == 255), state' = state })
    .then(register_method(method).fail())

  run test_missing_preload_rejected_at_finalization = init_abi_sequences(List(method, other_method), List(method))
    .then(set_storage(INPUT_TYPE, UNIT_VALUE))
    .then(preload_method(method))
    .then(enter_utxo(0))
    .then(return({ value: UNIT_VALUE }))
    .then(get_storage({ value: UNIT_VALUE }))
    .then(read_abi(method))
    .then(finalize_coordinator)
    .then(finish_transaction)
    .fail()

  run test_preload_order_rejected_at_finalization = init_abi_sequences(List(method, other_method), List(other_method, method))
    .then(set_storage(INPUT_TYPE, UNIT_VALUE))
    .then(preload_method(other_method))
    .then(preload_method(method))
    .then(enter_utxo(0))
    .then(return({ value: UNIT_VALUE }))
    .then(get_storage({ value: UNIT_VALUE }))
    .then(read_abi(other_method))
    .then(read_abi(method))
    .then(finalize_coordinator)
    .then(finish_transaction)
    .fail()

  run test_extra_preload_rejected_at_finalization = init_abi_sequences(List(method), List(method, other_method))
    .then(set_storage(INPUT_TYPE, UNIT_VALUE))
    .then(preload_method(method))
    .then(preload_method(other_method))
    .then(enter_utxo(0))
    .then(return({ value: UNIT_VALUE }))
    .then(get_storage({ value: UNIT_VALUE }))
    .then(read_abi(method))
    .then(read_abi(other_method))
    .then(finalize_coordinator)
    .then(finish_transaction)
    .fail()

  run test_preload_duplicates_preserved = init_abi_sequence(List(method, method))
    .then(set_storage(INPUT_TYPE, UNIT_VALUE))
    .then(preload_method(method))
    .then(preload_method(method))
    .then(enter_utxo(0))
    .then(return({ value: UNIT_VALUE }))
    .then(get_storage({ value: UNIT_VALUE }))
    .then(read_abi(method))
    .then(read_abi(method))
    .then(finalize_coordinator)
    .then(finish_transaction)
    .then(transaction_complete)

  run test_execution_does_not_change_initial_abi_binding = {
    state' = new_transaction(UTXO_ENTRY,
      List({ storage: UNIT_VALUE, methods: List(method) }),
      List({ utxo: 0, storage: UNIT_VALUE, methods: List(other_method) }))
  }
    .then(set_storage(INPUT_TYPE, UNIT_VALUE))
    .then(preload_method(method))
    .then(enter_utxo(0))
    .then(call_method(0, method, UNIT_VALUE))
    .then(enter_call(method, UNIT_VALUE))
    .then(yield_begin)
    .then(register_method(other_method))
    .then(return({ value: UNIT_VALUE }))
    .then(receive_call_result({ value: UNIT_VALUE }))
    .then(return({ value: UNIT_VALUE }))
    .then(get_storage({ value: UNIT_VALUE }))
    .then(read_abi(other_method))
    .then(finalize_coordinator)
    .then(finish_transaction)
    .then(transaction_complete)

  run test_multiple_input_utxos = {
    val first_storage = List(11, 12, 13, 14)
    val second_storage = List(21, 22, 23, 24)
    val inputs = List(
      { storage: first_storage, methods: List(method) },
      { storage: second_storage, methods: List(other_method) }
    )
    val outputs = List(
      { utxo: 0, storage: first_storage, methods: List(method) },
      { utxo: 1, storage: second_storage, methods: List(other_method) }
    )
    val first_handle = 7
    val second_handle = 8
    { state' = new_transaction({resource_ids: entry_resource_ids(List(Utxo(0), Utxo(1))), ...TX_ENTRY}, inputs, outputs) }
      .then(set_storage(INPUT_TYPE, first_storage))
      .then(preload_method(method))
      .then(set_storage(INPUT_TYPE, second_storage))
      .then(preload_method(other_method))
      // Both handles belong to the same coordinator, but resolve to different UTXOs.
      .then(begin_execution_resources(ENTRY, UNIT_VALUE, entry_resource_ids(List(Utxo(0), Utxo(1)))))
      .then(enter_call_resources(ENTRY, UNIT_VALUE, no_resources.replaceAt(0,{kind:1,handle:first_handle}).replaceAt(1,{kind:1,handle:second_handle})))
      .then(call_method(first_handle, method, UNIT_VALUE))
      .then(enter_call(method, UNIT_VALUE))
      .then(return({ value: UNIT_VALUE }))
      .then(receive_call_result({ value: UNIT_VALUE }))
      .then(call_method(second_handle, other_method, UNIT_VALUE))
      .then(enter_call(other_method, UNIT_VALUE))
      .then(return({ value: UNIT_VALUE }))
      .then(receive_call_result({ value: UNIT_VALUE }))
      .then(return({ value: UNIT_VALUE }))
      .then(get_storage({ value: first_storage }))
      .then(read_abi(method))
      .then(get_storage({ value: second_storage }))
      .then(read_abi(other_method))
      .then(finalize_coordinator)
      .then(finish_transaction)
      .then(transaction_complete)
  }

  run test_storage_during_execution_fails = init_transaction
    .then(set_storage(INPUT_TYPE, UNIT_VALUE))
    .then(preload_method(method))
    .then(enter_utxo(0))
    .then(call_method(0, method, UNIT_VALUE))
    .then(set_storage(INPUT_TYPE, UNIT_VALUE))
    .fail()

  run test_execution_before_inputs_loaded_fails = init_transaction
    .then(begin_execution(ENTRY, UNIT_VALUE).fail())

  run test_export_during_execution_fails = init_transaction
    .then(set_storage(INPUT_TYPE, UNIT_VALUE))
    .then(preload_method(method))
    .then(enter_utxo(0))
    .then(call_method(0, method, UNIT_VALUE))
    .then(get_storage({ value: UNIT_VALUE }))
    .fail()

  run test_preload_after_execution_starts_fails = init_transaction
    .then(set_storage(INPUT_TYPE, UNIT_VALUE))
    .then(preload_method(method))
    .then(enter_utxo(0))
    .then(call_method(0, method, UNIT_VALUE))
    .then(preload_method(method))
    .fail()

  run test_execution_before_input_abi_loaded_fails = init_transaction
    .then(set_storage(INPUT_TYPE, UNIT_VALUE))
    .then(begin_execution(ENTRY, UNIT_VALUE).fail())

  run test_missing_storage_export_fails = init_transaction
    .then(set_storage(INPUT_TYPE, UNIT_VALUE))
    .then(preload_method(method))
    .then(enter_utxo(0))
    .then(return({ value: UNIT_VALUE }))
    .then(finish_transaction)
    .fail()

  run test_centered_field_boundaries = init
    .then(new_utxo(CTOR, List(-FIELD_HALF, FIELD_HALF, -1, 0)))
    .then(enter_constructor(CTOR, List(-FIELD_HALF, FIELD_HALF, -1, 0)))
    .then(return({ value: UNIT_VALUE }))
    .then(receive_new_resource_handle({ value: 0 }))
    .then(return({ value: UNIT_VALUE }))
    .then(execution_complete)

  run test_above_centered_field_bound_fails = init
    .then(new_utxo(CTOR, List(FIELD_HALF + 1, 0, 0, 0)))
    .fail()

  run test_below_centered_field_bound_fails = init
    .then(new_utxo(CTOR, List(-FIELD_HALF - 1, 0, 0, 0)))
    .fail()

  run test_execution_satisfies_spec = init
    .then(new_utxo(CTOR, List(42, 0, 0, 0)))
    .then(enter_constructor(CTOR, List(42, 0, 0, 0)))
    .then(register_method(method))
    .then(return({ value: UNIT_VALUE }))
    .then(receive_new_resource_handle({ value: 0 }))
    .then(return({ value: UNIT_VALUE }))
    .then(execution_complete)

  run test_enter_constructor_requires_called_identity = init
    .then(new_utxo(CTOR, List(42, 0, 0, 0)))
    .then(enter_constructor("other constructor", List(42, 0, 0, 0)).fail())

  run test_enter_constructor_twice_fails = init
    .then(new_utxo(CTOR, List(42, 0, 0, 0)))
    .then(enter_constructor(CTOR, List(42, 0, 0, 0)))
    .then(enter_constructor(CTOR, List(42, 0, 0, 0)))
    .fail()

  run test_incomplete_execution_fails = init
    .then(new_utxo(CTOR, List(42, 0, 0, 0)))
    .then(enter_constructor(CTOR, List(42, 0, 0, 0)))
    .then(return({ value: UNIT_VALUE }))
    .then(execution_complete)
    .fail()

  run test_opcode_after_terminal_return_fails = init
    .then(new_utxo(CTOR, List(42, 0, 0, 0)))
    .then(enter_constructor(CTOR, List(42, 0, 0, 0)))
    .then(return({ value: UNIT_VALUE }))
    .then(receive_new_resource_handle({ value: 0 }))
    .then(return({ value: UNIT_VALUE }))
    .then(new_utxo(CTOR, List(7, 0, 0, 0)))
    .fail()

  run test_yield_from_coordinator_fails = init
    .then(yield_begin)
    .fail()

  run test_call_method_success =
    init
    .then(new_utxo(CTOR, List(42, 0, 0, 0)))
    .then(enter_constructor(CTOR, List(42, 0, 0, 0)))
    .then(register_method(method))
    .then(return({ value: UNIT_VALUE }))
    .then(receive_new_resource_handle({ value: 0 }))
    .then(call_method(0, method, List(42, 0, 0, 0)))
    .then(enter_call(method, List(42, 0, 0, 0)))
    .then(return({ value: List(7, 8, 0, 0) }))
    .then(receive_call_result({ value: List(7, 8, 0, 0) }))
    .then(return({ value: UNIT_VALUE }))
    .then(execution_complete)

  // Scope/dispatch semantics have their own focused suite in effect_scopes_test.qnt.
  run test_effect_during_constructor_execution_before_registration = init
    .then(push_effect_handler_frame(1))
    .then(add_effect_handler(method))
    .then(new_utxo(CTOR, UNIT_VALUE))
    .then(enter_constructor(CTOR, UNIT_VALUE))
    .then(raise_effect(method, UNIT_VALUE))
    .then(enter_effect_handler(1, method, UNIT_VALUE))
    .then(exit_effect_handler({ value: UNIT_VALUE }))
    .then(resume_effect({ value: UNIT_VALUE }))
    .then(register_method(method))
    .then(return({ value: UNIT_VALUE }))
    .then(receive_new_resource_handle({ value: 0 }))
    .then(pop_effect_handler_frame)
    .then(return({ value: UNIT_VALUE }))
    .then(execution_complete)

  run test_effect_after_registration_fails = init
    .then(new_utxo(CTOR, UNIT_VALUE))
    .then(enter_constructor(CTOR, UNIT_VALUE))
    .then(register_method(method))
    .then(raise_effect(method, UNIT_VALUE))
    .fail()

  run test_effect_after_resume_signal_fails = init
    .then(new_utxo(CTOR, UNIT_VALUE))
    .then(enter_constructor(CTOR, UNIT_VALUE))
    .then(register_method(method))
    .then(return({ value: UNIT_VALUE }))
    .then(receive_new_resource_handle({ value: 0 }))
    .then(call_method(0, method, UNIT_VALUE))
    .then(enter_call(method, UNIT_VALUE))
    .then(yield_begin)
    .then(raise_effect(method, UNIT_VALUE))
    .fail()

  // Returning from a method without `resume` preserves the current ABI.
  run test_method_call_without_resume_preserves_abi =
    init
    .then(new_utxo(CTOR, List(42, 0, 0, 0)))
    .then(enter_constructor(CTOR, List(42, 0, 0, 0)))
    .then(register_method(method))
    .then(return({ value: UNIT_VALUE }))
    .then(receive_new_resource_handle({ value: 0 }))
    .then(call_method(0, method, List(42, 0, 0, 0)))
    .then(enter_call(method, List(42, 0, 0, 0)))
    .then(return({ value: UNIT_VALUE }))
    .then(receive_call_result({ value: UNIT_VALUE }))
    .then(call_method(0, method, List(42, 0, 0, 0)))
    .then(enter_call(method, List(42, 0, 0, 0)))
    .then(return({ value: UNIT_VALUE }))
    .then(receive_call_result({ value: UNIT_VALUE }))
    .then(return({ value: UNIT_VALUE }))
    .then(execution_complete)

  run test_return_cannot_skip_method_result = init
    .then(new_utxo(CTOR, UNIT_VALUE))
    .then(enter_constructor(CTOR, UNIT_VALUE))
    .then(register_method(method))
    .then(return({ value: UNIT_VALUE }))
    .then(receive_new_resource_handle({ value: 0 }))
    .then(call_method(0, method, UNIT_VALUE))
    .then(enter_call(method, UNIT_VALUE))
    .then(return({ value: UNIT_VALUE }))
    .then(return({ value: UNIT_VALUE }))
    .fail()

  run test_effect_cannot_skip_method_result = init
    .then(new_utxo(CTOR, UNIT_VALUE))
    .then(enter_constructor(CTOR, UNIT_VALUE))
    .then(register_method(method))
    .then(return({ value: UNIT_VALUE }))
    .then(receive_new_resource_handle({ value: 0 }))
    .then(call_method(0, method, UNIT_VALUE))
    .then(enter_call(method, UNIT_VALUE))
    .then(return({ value: UNIT_VALUE }))
    .then(raise_effect(other_method, UNIT_VALUE))
    .fail()

  run test_return_cannot_skip_new_utxo_handle = init
    .then(new_utxo(CTOR, UNIT_VALUE))
    .then(enter_constructor(CTOR, UNIT_VALUE))
    .then(return({ value: UNIT_VALUE }))
    .then(return({ value: UNIT_VALUE }))
    .fail()

  run test_effect_cannot_skip_new_utxo_handle = init
    .then(new_utxo(CTOR, UNIT_VALUE))
    .then(enter_constructor(CTOR, UNIT_VALUE))
    .then(return({ value: UNIT_VALUE }))
    .then(raise_effect(other_method, UNIT_VALUE))
    .fail()

  run test_constructor_and_entrypoint_results_are_unit = init
    .then(new_utxo(CTOR, UNIT_VALUE))
    .then(enter_constructor(CTOR, UNIT_VALUE))
    .then(return({ value: List(1, 0, 0, 0) }))
    .fail()

  run test_entrypoint_result_is_unit = init
    .then(return({ value: List(1, 0, 0, 0) }))
    .fail()

  run test_enter_call_twice_fails =
    init
    .then(new_utxo(CTOR, List(42, 0, 0, 0)))
    .then(enter_constructor(CTOR, List(42, 0, 0, 0)))
    .then(register_method(method))
    .then(return({ value: UNIT_VALUE }))
    .then(receive_new_resource_handle({ value: 0 }))
    .then(call_method(0, method, List(42, 0, 0, 0)))
    .then(enter_call(method, List(42, 0, 0, 0)))
    .then(enter_call(method, List(42, 0, 0, 0)))
    .fail()

  run test_enter_call_with_wrong_method_fails =
    init
    .then(new_utxo(CTOR, List(42, 0, 0, 0)))
    .then(enter_constructor(CTOR, List(42, 0, 0, 0)))
    .then(register_method(method))
    .then(return({ value: UNIT_VALUE }))
    .then(receive_new_resource_handle({ value: 0 }))
    .then(call_method(0, method, List(42, 0, 0, 0)))
    .then(enter_call(other_method, List(42, 0, 0, 0)))
    .fail()

  run test_call_unregistered_method_fails =
    init
    .then(new_utxo(CTOR, List(42, 0, 0, 0)))
    .then(enter_constructor(CTOR, List(42, 0, 0, 0)))
    .then(register_method(method))
    .then(return({ value: UNIT_VALUE }))
    .then(receive_new_resource_handle({ value: 0 }))
    .then(call_method(0, other_method, List(42, 0, 0, 0)))
    .fail()

  // A shared method dictionary does not make registrations global.
  run test_method_registered_only_by_another_utxo_fails = init
    .then(new_utxo(CTOR, UNIT_VALUE))
    .then(enter_constructor(CTOR, UNIT_VALUE))
    .then(register_method(method))
    .then(return({ value: UNIT_VALUE }))
    .then(receive_new_resource_handle({ value: 0 }))
    .then(new_utxo(CTOR, UNIT_VALUE))
    .then(enter_constructor(CTOR, UNIT_VALUE))
    .then(register_method(other_method))
    .then(return({ value: UNIT_VALUE }))
    .then(receive_new_resource_handle({ value: 1 }))
    .then(call_method(1, method, UNIT_VALUE))
    .fail()

  // Both UTXOs expose the same hash; resuming A must not reset B's ABI.
  run test_yield_preserves_another_utxos_abi = init
    .then(new_utxo(CTOR, UNIT_VALUE))
    .then(enter_constructor(CTOR, UNIT_VALUE))
    .then(register_method(method))
    .then(return({ value: UNIT_VALUE }))
    .then(receive_new_resource_handle({ value: 0 }))
    .then(new_utxo(CTOR, UNIT_VALUE))
    .then(enter_constructor(CTOR, UNIT_VALUE))
    .then(register_method(method))
    .then(return({ value: UNIT_VALUE }))
    .then(receive_new_resource_handle({ value: 1 }))
    .then(call_method(0, method, UNIT_VALUE))
    .then(enter_call(method, UNIT_VALUE))
    .then(yield_begin)
    .then(register_method(other_method))
    .then(return({ value: UNIT_VALUE }))
    .then(receive_call_result({ value: UNIT_VALUE }))
    .then(call_method(1, method, UNIT_VALUE))
    .then(enter_call(method, UNIT_VALUE))
    .then(return({ value: UNIT_VALUE }))
    .then(receive_call_result({ value: UNIT_VALUE }))
    .then(return({ value: UNIT_VALUE }))
    .then(execution_complete)

  run test_duplicate_method_registration_is_idempotent =
    init
    .then(new_utxo(CTOR, List(42, 0, 0, 0)))
    .then(enter_constructor(CTOR, List(42, 0, 0, 0)))
    .then(register_method(method))
    .then(register_method(method))
    .then(return({ value: UNIT_VALUE }))
    .then(receive_new_resource_handle({ value: 0 }))
    .then(return({ value: UNIT_VALUE }))
    .then(execution_complete)

  run test_stale_method_after_yield_fails =
    init
    .then(new_utxo(CTOR, List(42, 0, 0, 0)))
    .then(enter_constructor(CTOR, List(42, 0, 0, 0)))
    .then(register_method(method))
    .then(return({ value: UNIT_VALUE }))
    .then(receive_new_resource_handle({ value: 0 }))
    .then(call_method(0, method, List(42, 0, 0, 0)))
    .then(enter_call(method, List(42, 0, 0, 0)))
    .then(yield_begin)
    .then(register_method(other_method))
    .then(return({ value: UNIT_VALUE }))
    .then(receive_call_result({ value: UNIT_VALUE }))
    .then(call_method(0, method, List(42, 0, 0, 0)))
    .fail()

  run test_return_with_wrong_result_fails =
    init
    .then(new_utxo(CTOR, List(42, 0, 0, 0)))
    .then(enter_constructor(CTOR, List(42, 0, 0, 0)))
    .then(register_method(method))
    .then(return({ value: UNIT_VALUE }))
    .then(receive_new_resource_handle({ value: 0 }))
    .then(call_method(0, method, List(42, 0, 0, 0)))
    .then(enter_call(method, List(42, 0, 0, 0)))
    .then(return({ value: List(7, 9, 0, 0) }))
    .then(receive_call_result({ value: List(7, 8, 0, 0) }).fail())
}
