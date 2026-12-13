module owned_destination {
  import starstream.* from "./starstream"
  import utils.* from "./utils"

  pure val ENTRY = "entry"
  pure val TX_ENTRY = {
    script: ENTRY,
    arguments: UNIT_VALUE,
    resource_ids: entry_resource_ids(List(Utxo(0), Utxo(1), Token(0))),
  }
  pure val METHOD = "0000000000000001000000000000000100000000000000010000000000000001"

  action init_transaction = {
    state' = new_transaction(TX_ENTRY,
      List({ storage: UNIT_VALUE, methods: List(METHOD) },
           { storage: UNIT_VALUE, methods: List(METHOD) }),
      List({ utxo: 0, storage: UNIT_VALUE, methods: List(METHOD) },
           { utxo: 1, storage: UNIT_VALUE, methods: List(METHOD) }))
  }

  action owned_checkpoint = init_transaction
    .then({ state' = { input_tokens: List({ owner: 0, storage: UNIT_VALUE }), ...state } })
    .then(set_storage(UNIT_VALUE))
    .then(preload_method(METHOD))
    .then(set_storage(UNIT_VALUE))
    .then(preload_method(METHOD))
    .then(set_token_storage(UNIT_VALUE, 3))
    .then(begin_execution_resources(ENTRY, UNIT_VALUE, TX_ENTRY.resource_ids))
    .then(enter_call_resources(
      ENTRY,
      UNIT_VALUE,
      no_resources
        .replaceAt(0, { kind: 1, handle: 7 })
        .replaceAt(1, { kind: 1, handle: 9 })
        .replaceAt(2, { kind: 2, handle: 8 })
    ))
    .then(all {
      assert(state.token_owners.get(Token(0)) == Utxo(0)),
      assert(state.resource_resolver.get({ holder: ENTRY_COORDINATOR, handle: 9 }) == Utxo(1)),
      state' = state,
    })

  run test_attach_to_other_holder_requires_detach = owned_checkpoint
    .then(attach(8, 9).fail())

  run test_attach_after_explicit_owner_clear = owned_checkpoint
    .then({ state' = { token_owners: Map(), ...state } })
    .then(attach(8, 9))
    .then(all {
      assert(state.token_owners.get(Token(0)) == Utxo(1)),
      assert(state.curr == Token(0)),
      assert(state.curr_cid_phase == CallEnterPending),
      state' = state,
    })
}
