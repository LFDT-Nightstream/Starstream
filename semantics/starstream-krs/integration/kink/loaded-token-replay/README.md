# Loaded token callback replay

The observation follows `send_single_token_from_storage` at the pinned Starstream revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
It compiles the unchanged payment and token sources as separate components, restores `MyToken` with `attached = 0`, and passes the detached token to the payment export with recipient `17`. [Pinned test selector](../../../../../starstream-proving-runtime/tests/runtime_e2e.rs) · [Payment source](../../../../../examples/pay_to_public_key.star) · [Token source](../../../../../starstream-to-wasm/tests/inputs/token_attach.star)

The native observation decodes the coordinator's attachment to the alias of its constructed UTXO and the recorded callback entry on the loaded token's process.
The execution-only interleaver and Quint accept the captured histories.
The separate storage getters then observe `attached = 1` and the payment output's recipient `17`.
The snapshot keeps token index `0`, token process index `1`, destination UTXO index `0`, and UTXO process index `2`. [Native adapter](../handoffs/native-ledger-oracle/src/loaded_token_trace.rs) · [Snapshot](snapshots/native-loaded-token-callback/proving/send-single-token-from-storage.json)

The initial token is a detached argument at entry.
Transaction-format token inputs require an owner index into the loaded UTXOs.
Execution-only replay ends at the coordinator return, and getter steps are checked separately.
The pinned Rust test also checks the circuit against the Wasm event commitments. [Interleaver](../../../../../starstream-interleaving-spec/src/interleaver.rs)

## Canonical KRS replay

The KRS observer elaborates both original modules with the ledger WIT catalog and selects the payment module as entry.
It hydrates a detached token from the checked `MyToken` declaration and its storage field map.
The guest records the declared token load, callback entry, storage write, callback return, and committed attachment. [KRS observer](observe-krs.ts)

The projection allocates logical aliases from the guest input, constructor handle receipt, and callback destination.
It checks the final storage and attachment against the guest observations before replaying the execution through the same native interleaver and Quint.
The peer compares initial and final storage, output recipient, the attachment's token and destination process indices, and successful execution-only replay. [Guest projection](../token-replay/project-token.ts)

Run the comparison from the Starstream KRS workspace with `KRS` configured.

```sh
cargo build --offline --locked --manifest-path integration/kink/handoffs/native-ledger-oracle/Cargo.toml
bun progress.ts run integration integration/kink/loaded-token-replay compare --locked
```
