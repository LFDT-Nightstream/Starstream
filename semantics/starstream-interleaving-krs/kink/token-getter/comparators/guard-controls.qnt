module guard_controls {
  import starstream.* from "../../../../../starstream-interleaving-spec/spec/starstream"
  import replay_trace.before_token_getter from "../../../../../starstream-interleaving-spec/spec/test"

  run token_getter_guard_checkpoint = before_token_getter

  run test_token_getter_guard_loading = before_token_getter
    .then({ state' = { tx_phase: Loading, ...state } })
    .then(get_token_storage(3, { value: UNIT_VALUE }).fail())

  run test_token_getter_guard_finished = before_token_getter
    .then({ state' = { tx_phase: Finished, ...state } })
    .then(get_token_storage(3, { value: UNIT_VALUE }).fail())

  run test_token_getter_guard_cursor_before_token_outputs = before_token_getter
    .then({ state' = { output_cursor: 0, ...state } })
    .then(get_token_storage(3, { value: UNIT_VALUE }).fail())

  run test_token_getter_guard_missing_output_row = before_token_getter
    .then({ state' = { output_tokens: List(), ...state } })
    .then(get_token_storage(3, { value: UNIT_VALUE }).fail())

  run test_token_getter_guard_unallocated_token = before_token_getter
    .then({ state' = { next_token_id: 0, ...state } })
    .then(get_token_storage(3, { value: UNIT_VALUE }).fail())

  run test_token_getter_guard_wrong_output_index = before_token_getter
    .then({ state' = { output_tokens: List({ token: 1, owner: 0, storage: UNIT_VALUE }), ...state } })
    .then(get_token_storage(3, { value: UNIT_VALUE }).fail())

  run test_token_getter_guard_short_storage = before_token_getter
    .then({ state' = { output_tokens: List({ token: 0, owner: 0, storage: List(0, 0, 0) }), ...state } })
    .then(get_token_storage(3, { value: List(0, 0, 0) }).fail())
}
