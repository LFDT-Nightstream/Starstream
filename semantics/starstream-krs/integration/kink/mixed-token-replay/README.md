# Mixed token allocation

The pinned Quint selector `test_mint_after_input_token` loads token `0` with UTXO `0` as its owner, mints and attaches token `1` to the same UTXO, and finalizes both tokens.
The fixture exercises that allocation order with the original payment and token sources, the existing payment mint definition, and one added coordination script. [Pinned model](../../../../../starstream-interleaving-spec/spec/test.qnt) · [Source extension](mint-after-input.star)

The native and KRS observers first run the original `send_single_token` script with a detached `MyToken`.
They restore the resulting payment output and its token with storage `attached = 1`.
The mixed script receives both original resources, keeps the loaded token in place, and mints and attaches a new `PaymentToken` with amount `42`.
The embedding supplies the loaded token's owner from the setup attachment. [Native observer](../handoffs/native-ledger-oracle/src/mixed_token_trace.rs) · [KRS observer](observe-krs.ts)

The native observer restores the UTXO in its own Wasmtime instance and derives the entry aliases from the captured coordinator arguments.
It reads both actual token getters and decodes their captured finalization steps.
The KRS observer projects its observed handles and callbacks with logical process-local aliases and verifies token storage and ownership against the final guest state.
Both observers use the native interleaver and Quint to verify their transaction statements.

The required peer compares input owner and storage, both ordered output token IDs with owners and storage, token process indices, and replay completion.
The retained token is ID `0` in process `2`, with storage `1`.
The minted token is ID `1` in process `3`, with storage `42`.
Both belong to UTXO `0`. [KINK flow](FLOW.toml)

This comparison exercises the compiled native and KRS guest paths at the interleaver statement boundary.
Native public ledger transactions currently omit token input and output metadata.
Ledger submission and circuit proof evidence remain separate.

Run the pinned selector from `starstream-interleaving-spec`.

```sh
./node_modules/.bin/quint test spec/test.qnt --main replay_trace --match '^test_mint_after_input_token$' --backend=typescript
```

Run the peer from `semantics/starstream-krs` with `KRS` configured.

```sh
cargo build --offline --locked -p starstream-krs --features native-oracle --bin starstream-native-oracle
cargo build --offline --locked --manifest-path integration/kink/handoffs/native-ledger-oracle/Cargo.toml
bun progress.ts run integration integration/kink/mixed-token-replay compare --locked
```
