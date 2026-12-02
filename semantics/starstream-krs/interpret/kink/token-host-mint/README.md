# Host mint and burn

The original Rust `my_mint` test calls the token mint export through the host, reads the returned token's storage, then burns that handle.
The native observer compiles the pinned fixture and performs the same host calls.
The KRS implementation reads the checked graph generated from those source bytes and invokes its mint and burn embedding actions.
The comparison matches storage `total = 1`, the typed burn result `U64(1)`, the ordered ABI-qualified event `my-token-events/test(U64(1))`, and zero UTXO outputs.
The guest checks the emitted event's checked parameter, the absence of `Create` outputs, and empty pending invocation, continuation, and effect state. [Native Rust test](../../../../../starstream-runtime/tests/token_mint_burn.rs) · [Flow](FLOW.toml)

The KRS queries check the concrete handle returned by mint, the storage receipt before burn, the consumed token state, and refusal before allocation for an unknown mint, the burn callable, a foreign contract, and invalid arguments.
The foreign control supplies a valid checked declaration in a second contract outside the selected host's module set.
The existing coordinator mint and burn use the same token body rules.
The native observer separately checks compiled component imports and exports, the token storage carrier, and the native table and stacks.
Its `--script` mode checks the original coordinator export, event carriers, and native cleanup for the [ABI-qualified event peer](../../../integration/kink/token-callbacks/event-identity/README.md).
The comparison covers the successful boundary and the queries cover the KRS refusal states. [Expectations](EXPECTATIONS.toml)

Run from the Starstream KRS workspace with `KRS` set to the local executable.

```sh
bun interpret/kink/token-host-mint/build-native.ts
bun interpret/kink/token-host-mint/generate.ts
bun progress.ts run interpret interpret/kink/token-host-mint compare --locked
bun progress.ts run interpret interpret/kink/token-host-mint query --lock interpret/kink/token-host-mint/kink.lock --locked --no-explain
```

Set `CARGO_TARGET_DIR` to reuse an existing Cargo build cache.
Set `STARSTREAM_NATIVE_HOST_TOKEN_MINT_ORACLE` to use an already-built pinned observer.
