module attachment_guard_checkpoints {
  import starstream.* from "./starstream"
  import utils.* from "./utils"
  import replay_trace.ENTRY from "./test"
  import replay_trace.fresh from "./test"

  pure val CONSTRUCTOR = "constructor"
  pure val METHOD_ID = "0000000000000001000000000000000100000000000000010000000000000001"

  action before_attach = fresh
    .then(set_token_storage(UNIT_VALUE, 3))
    .then(begin_execution_resources(ENTRY, UNIT_VALUE, entry_resource_ids(List(Token(0)))))
    .then(enter_call_resources(ENTRY, UNIT_VALUE, no_resources.replaceAt(0, { kind: 2, handle: 8 })))
    .then(new_utxo(CONSTRUCTOR, UNIT_VALUE))
    .then(enter_constructor(CONSTRUCTOR, UNIT_VALUE))
    .then(register_method(METHOD_ID))
    .then(return({ value: UNIT_VALUE }))
    .then(receive_new_resource_handle({ value: 7 }))
    .then(upcast(7, 9))

  run test_attach_in_handler_phase = before_attach
    .then({ state' = { curr_cid_phase: EffectHandlerExecuting, effect_local_depth: 2, ...state } })
    .then(attach(8, 9))
    .then(all {
      assert(state.token_owners.get(Token(0)) == Utxo(0)),
      assert(state.curr == Token(0)),
      assert(state.curr_cid_phase == CallEnterPending),
      assert(state.effect_local_depth == 0),
      state' = state,
    })

  run test_attach_rejects_pending_phase = before_attach
    .then({ state' = { curr_cid_phase: CallResultPending, ...state } })
    .then(attach(8, 9).fail())

  run test_attach_rejects_loading = before_attach
    .then({ state' = { tx_phase: Loading, ...state } })
    .then(attach(8, 9).fail())

  run test_attach_rejects_finished = before_attach
    .then({ state' = { tx_phase: Finished, ...state } })
    .then(attach(8, 9).fail())

  run test_attach_rejects_missing_local_receiver = before_attach
    .then(attach(80, 9).fail())

  run test_attach_rejects_missing_local_destination = before_attach
    .then(attach(8, 90).fail())

  run test_attach_rejects_zero_call_depth = before_attach
    .then({ state' = { call_stack: [], ...state } })
    .then(attach(8, 9).fail())

  run test_enter_attach_rejects_zero_call_depth = before_attach
    .then(attach(8, 9))
    .then({ state' = { call_stack: [], ...state } })
    .then(enter_attach(42, 3).fail())

  run test_enter_attach_rejects_occupied_destination = before_attach
    .then(attach(8, 9))
    .then({ state' = { resource_resolver: state.resource_resolver.put({holder: Token(0), handle: 42}, Utxo(0)), ...state } })
    .then(enter_attach(42, 3).fail())
}
