# Host load and burn

The native observer uses the original `token_mint_burn.star` source and follows the pinned Rust `load` test. It loads `MyToken` with `total = 42`, reads the token's storage through the Wasmtime export, and calls `my_burn` through the native host API. It checks host resource, output, instance-stack, and effect-stack cleanup after return. [Native Rust suite](../../../../../starstream-runtime/tests/token_mint_burn.rs) · [Native observer](../upstream/native-token-load-burn.rs)

The KRS case elaborates the same source. It hydrates the checked `MyToken` declaration with the same field value and makes a host burn invocation. The required comparison checks the observed storage, `U64(42)` burn result, `my-token-events/test(U64(42))`, zero new UTXOs, and empty pending invocations, continuations and effect scopes.
The native adapter checks physical cleanup and the storage carrier. The KRS trace and result independently check the logical observations. The independent query checks that the consumed token has no live state after return. [Flow](FLOW.toml) · [Expectation](EXPECTATIONS.toml)

Run from the Starstream KRS workspace with `KRS` set.

```sh
cargo build --offline --locked -p starstream-krs --features native-oracle --bin starstream-native-oracle
bun interpret/kink/token-load-burn/generate.ts
bun progress.ts run interpret interpret/kink/token-load-burn compare --locked
bun progress.ts run interpret interpret/kink/token-load-burn query --lock interpret/kink/token-load-burn/kink.lock --locked --no-explain
```
