# Token callbacks after direct host setup

Both cases run the original `token_attach.star` source from Starstream revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`. [Native Rust selectors](../../../../../../starstream-runtime/tests/token_attach.rs) · [Shared source](../../../../../../starstream-to-wasm/tests/inputs/token_attach.star)

- `move_token` constructs two `Holder` UTXOs, passes the two returned handles to the original script, and compares `attached(1)`, `detached(0)`, and `attached(1)` in order.
- `attach_minted_token` mints `MyToken` through the host, constructs a holder, passes the token and holder handles to `attach_any`, and compares `attached(1)`.

The KRS adapter checks the two setup recipes in the same execution as the script, including the suspended constructor receipts, the detached mint receipt, and the ordered callbacks and owner changes on the same token.
Each emitted event must come from the token process under `MyTokenEvents` and match a checked `U64` parameter.
The required comparison covers completion and ordered events.
The native observer also checks its instance and effect stacks, and KRS checks that pending invocations, continuations, and effect scopes are empty. [Native observer](../native.rs) · [Flow](FLOW.toml)

The [hydrated-input corpus](../README.md) covers invoking the two scripts from preexisting checkpoints.

Run from `semantics/starstream-krs` with `KRS` configured.
Set `STARSTREAM_NATIVE_ORACLE` to the existing pinned `starstream-pinned-token-input-oracle` executable for a comparison with the named pin.
The adapter accepts the standalone pinned observer response and the response from the shared native oracle running the same observer.

```sh
bun progress.ts run integration integration/kink/token-host-inputs/direct compare --locked --jobs 2
```
