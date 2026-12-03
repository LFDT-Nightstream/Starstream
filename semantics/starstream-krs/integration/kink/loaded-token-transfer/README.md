# Attached input token transfer

The fixture starts with the original pay-to-public-key and token callback sources.
The setup script calls `send_single_token` with a detached `MyToken`, which attaches it to the first payment output, and creates a second holder.
Both observers restore the two holder snapshots and the first output's attached token for the transfer.
The transfer script detaches the concrete `MyToken` from its original holder and calls the original `attach_any` helper to attach it to the second holder. [Setup](prepare.star) · [Transfer](transfer.star)

The native observer reads the token storage, owner, and holder storage from the setup run.
Wasmtime runs the transfer script through the upstream test host, which records both callback operations and application events against the same loaded resource identity.
The KRS observer checks the loaded declaration and initial owner, the ordered token callback entries, writes, returns and ownership commits, and the application event attributed to the same token in each callback.
The peer compares the initial and final storage, the two owners, and the ordered callback identities and counts.
Token `0` leaves holder `0` with count `0` and enters holder `1` with count `1`.
Its storage before and after the transfer is `1`. [Native and KRS peer](FLOW.toml)

The fixture follows the concrete-token detach used in the original token source.
The native compiler rejected an otherwise equivalent script with erased `Token` as the detach receiver, with `no callable found for method 4294967293 on type Token`.
KRS executed that erased-token form during the probe. [Original token source](../../../../../starstream-to-wasm/tests/inputs/token_attach.star)

## Pinned replay boundary

The locked runtime check `loaded-token-transfers-after-detach` holds for the native test host and the KRS guest. The guest trace records detach callback entry, return and ownership commit before the attach to holder 1. Transaction replay first refuses zero-based event 4, the `TokenCallbackEntered` detach for handle 5, token index 0 and source holder 0, with `Invalid attachment entry for token 5`. The projection translates only attach entry and commit. [Runtime check](kink.lock#L68) · [Guest observations](observe-krs.ts#L106) · [Projection](../token-replay/project-token.ts#L214)

At Starstream revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`, the trace and event codec specialize `Attach` and `EnterAttach`.
The concrete detach import is classified as `Advice`, so its atomic import contributes no detach event.
Its callback export is an ordinary `EnterCall`. In the distinct-coordinator capture the scheduler reaches the token on the attach request and encounters that pending detach callback.
The ordinary token method scheduler rejection is a separate guard. [Trace vocabulary](../../../../../starstream-interleaving-spec/src/trace.rs#L220) · [Import classification](../../../../../starstream-proving-runtime/src/templates.rs#L976) · [Import fallback](../../../../../starstream-proving-runtime/src/templates.rs#L1030) · [Callback classification](../../../../../starstream-proving-runtime/src/templates.rs#L414)

The pinned Quint input load binds the ledger owner. Attach requires absence of an owner, and the action set has no transition that clears it. Quint 0.32.0 with the TypeScript backend passed all three pinned attach selectors, including the detached callback positive and the owned-input refusal. A separate two-holder control against the same pinned model also confirmed refusal when the destination resolves to a different holder. A positive transaction comparison needs a detach call and callback entry with an owner-checked clear transition, followed by attach before finalization. Transaction replay and proof coverage for this transfer remain open. [Owner binding](../../../../../starstream-interleaving-spec/spec/starstream.qnt#L307) · [Attach guard](../../../../../starstream-interleaving-spec/spec/starstream.qnt#L743) · [Pinned tests](../../../../../starstream-interleaving-spec/spec/test.qnt#L42)

Two native captures exercise that boundary. The same-instance run refuses during trace decoding. A distinct coordinator reaches the interleaver, which rejects the unfinished token history. An independent peer comparison checks the guest callback prefix in the same fixture. [Traced transfer corpus](traced/README.md)

The instrumented test host records successful callback completion and the owner change. At the same pin, the ledger server host rejects both attach and detach, and its public proof verifier supplies empty token vectors in the transaction statement.
At the observed post-guest checkpoint, Quint and KRS both admit the token getter for the new owner and disable it for the stale owner. [Ledger host](../../../../../starstream-ledger/src/server/runtime.rs#L126) · [Transaction statement](../../../../../starstream-ledger/src/client/runtime/transaction_proof.rs#L226) · [Finalization comparison](traced/finalization/README.md)

Run the runtime peer from `semantics/starstream-krs` with `KRS` configured.

```sh
cargo build --offline --locked -p starstream-krs --features native-oracle --bin starstream-native-oracle
bun progress.ts run integration integration/kink/loaded-token-transfer compare --locked
```
