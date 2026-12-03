# Token output finalization

This corpus reuses the [minted-token](../token-replay/) and [mixed-token](../mixed-token-replay/) source fixtures.
Each case begins with a successful transaction from native Wasmtime capture and canonical checked KRS guest execution.
The existing interleaver merges the guest's instance events into a trace and statement.

The first token storage getter targets minted token 0 in the fresh case and loaded token 0 in the mixed case.
Each invalid comparison changes one of the output owner, the interface word presented by the getter, or the storage word presented by the getter.
The real Quint verifier must reject at that getter index.
The native snapshot retains that index, and the peer projects the target token and dispositions because each execution can produce a different count of preceding trace steps.

For the minted token, the observer also removes its one recorded attachment interaction and keeps the output row and getter.
The fixture's attachment callback leaves token storage unchanged.
The retained prefix must replay until the getter rejects for the missing owner.
For the loaded token, the input setter initializes its owner from the transaction statement.
The trace observer records `RequiresStateMutation` for missing loaded owner.
The pinned `test_token_getter_rejects_missing_owner` selector independently clears the owner map immediately before invoking the loaded token's getter, while keeping its output row.
The getter selectors and admission test were checked against Starstream revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`. [test.qnt](../../../../../starstream-interleaving-spec/spec/test.qnt#L103), [starstream.qnt](../../../../../starstream-interleaving-spec/spec/starstream.qnt#L377)

The interleaving KRS getter reads the exact checkpoint from the pinned positive and missing-owner selectors.
The rejected getter runs after the UTXO storage and ABI scan with an empty owner map and a declared output for token 0 and owner UTXO 0.
The checkpoint comparison observes the cursor advance with the owner present and the disabled transition after the owner map is cleared.
This source-trace corpus retains `RequiresStateMutation` for the loaded-token case because the native input setter assigns its owner. [Independent getter checkpoint](../../../../starstream-interleaving-krs/README.md)

The native admission selector `verification_preparation_rejects_wrong_setter_kind` calls `prepare_verification` and checks that mismatched UTXO and token setters report `wrong resource kind`.
The input-preparation corpus compares that behavior before trace replay. [Input setter kinds](../input-setter-kinds/)
The integration corpus covers executable trace verification through Quint at transaction finalization. [runtime_e2e.rs](../../../../../starstream-proving-runtime/tests/runtime_e2e.rs#L297)

Run the five pinned Quint selectors from `starstream-interleaving-spec/`.

```sh
./node_modules/.bin/quint test spec/test.qnt --main replay_trace \
  --match '^test_token_getter_(finalizes_attached_token|rejects_(missing_owner|wrong_owner|wrong_interface|wrong_storage))$' \
  --backend=typescript --verbosity=3
```

Run the native admission selector from the pinned Starstream checkout.

```sh
cargo test --locked --release -p starstream-proving-runtime --test runtime_e2e \
  -- --exact verification_preparation_rejects_wrong_setter_kind
```

Rebuild the scoped oracles and run the KINK corpus from `semantics/starstream-krs/`.

```sh
cargo build --offline --locked -p starstream-krs --features native-oracle --bin starstream-native-oracle
cargo build --offline --locked --manifest-path integration/kink/handoffs/native-ledger-oracle/Cargo.toml
bun progress.ts run integration integration/kink/token-finalization compare --locked
```
