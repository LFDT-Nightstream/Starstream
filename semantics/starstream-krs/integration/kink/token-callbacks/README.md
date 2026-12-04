# Token application events

The callback case runs the upstream embedded test `Attach a token to concrete utxos` from its original source.
The test constructs two `Holder` UTXOs and calls `move_token`.
That script mints a token, attaches it to the first holder, detaches it, and calls `attach_any` to attach it to the second holder. [Upstream source](../../../../../starstream-to-wasm/tests/inputs/token_attach.star)

The native adapter loads the compiled test export in Wasmtime and captures scalar application events.
The KRS adapter selects the same named test in the checked graph, evaluates it, and projects the application events emitted by the token process.
The peer compares termination and the ordered event names and counts.
The native capture records `attached(1)`, `detached(0)`, and `attached(1)`. [KINK flow](FLOW.toml)

The holder case runs `Reuse a holder across attach and detach`, which attaches, detaches and reattaches a token on the same holder, attaches a second token to it, and returns it.
The holder is borrowed by each `attach` and `detach`, so it stays usable throughout.
The native capture records `attached(1)`, `detached(0)`, and three `attached(1)`. [Holder source](../../../../../starstream-to-wasm/tests/inputs/token_attach_holder.star)

The mint-and-burn case calls the original exported script `call_token_mint` with no arguments.
The Wasmtime and KRS observers agree on return and the ordered events `test(10)`, `test(1)`, `test(20)`, and `test(1)`.
The final event comes from the script's use of the burn return value. [Upstream source](../../../../../starstream-to-wasm/tests/inputs/token_mint_burn.star) · [Native capture](snapshots/native-token-callbacks/starstream-runtime/token_mint_burn/call_token_mint.json)

The original native `token_mint_burn` suite passed all three cases on Starstream `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a` with `cargo test --offline --locked --release -p starstream-runtime --test token_mint_burn`.
Its `call_token_mint` assertion also checks host table, output, and stack cleanup. [Native Rust suite](../../../../../starstream-runtime/tests/token_mint_burn.rs)

The native Rust `move_token` test constructs the two holders through the host API and checks the same event order and empty instance and effect stacks.
Its scoped native selector passed separately.
The peer check covers embedded guest execution and application events.
Token statement replay is covered by the separate native capture and interleaver corpus. [Native Rust test](../../../../../starstream-runtime/tests/token_attach.rs) · [Token replay](../token-replay/README.md)

Run from the Starstream KRS workspace with `KRS` configured.

```sh
cargo build --offline --locked -p starstream-krs --features native-oracle --bin starstream-native-oracle
bun progress.ts run integration integration/kink/token-callbacks compare --locked
```
