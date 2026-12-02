module owned_destination {
  import starstream.* from "./starstream"

  pure val ENTRY = "entry"
  pure val TX_ENTRY = { script: ENTRY, arguments: UNIT_VALUE }
  pure val METHOD = "0000000000000001000000000000000100000000000000010000000000000001"

  action init_transaction = {
    state' = new_transaction(TX_ENTRY,
      List({ storage: UNIT_VALUE, methods: List(METHOD) },
           { storage: UNIT_VALUE, methods: List(METHOD) }),
      List({ utxo: 0, storage: UNIT_VALUE, methods: List(METHOD) },
           { utxo: 1, storage: UNIT_VALUE, methods: List(METHOD) }))
  }

  run test_attach_to_other_holder_requires_detach = init_transaction
    .then({ state' = { input_tokens: List({ owner: 0, storage: UNIT_VALUE }), ...state } })
    .then(set_storage(UNIT_VALUE, 7))
    .then(preload_method(METHOD))
    .then(set_storage(UNIT_VALUE, 9))
    .then(preload_method(METHOD))
    .then(set_token_storage(UNIT_VALUE, 8, 3))
    .then(begin_execution(ENTRY, UNIT_VALUE))
    .then(enter_call(ENTRY, UNIT_VALUE))
    .then(all {
      assert(state.token_owners.get(Token(0)) == Utxo(0)),
      assert(state.resource_resolver.get({ holder: ENTRY_COORDINATOR, handle: 9 }) == Utxo(1)),
      state' = state,
    })
    .then(attach(8, 9).fail())
}
