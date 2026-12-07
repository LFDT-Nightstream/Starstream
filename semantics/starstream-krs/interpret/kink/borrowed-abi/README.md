# Borrowed UTXO ABI probe

Both cases reuse the upstream consumer and the archived provider sources. The present provider yields with `MyAbi` and the call returns `42`. The absent provider yields without methods and the consumer returns `0`. [Consumer](../../../../../starstream-to-wasm/tests/inputs/if_abi.star) · [Archived providers](../../../integration/kink/fixtures/host)

The checker puts the method list in the checked ABI probe and resolves the narrowed receiver's method within the successful branch. The guest hydrates the provider at its first suspension and checks the advertised methods there. KINK compares the typed return value and termination with the native invocation, which constructs the provider in a separate Wasmtime component and passes a borrowed handle. The guest patterns also check that the provider remains live in both cases. [Projection](FLOW.toml) · [Patterns](EXPECTATIONS.toml)

The native compiler at `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a` hashes the name of each ABI method for the capability test. The checker still uses the declared signature for the selected call. The two archived cases exercise one probe and at most one method call per narrowed block. Broader ownership and the compiler's single-use diagnostic are outside these witnesses.

From the Starstream KRS workspace, generate the checked cases, build the native oracle, and verify the locked results.

```sh
bun interpret/kink/borrowed-abi/generate.ts
cargo build --locked -p starstream-krs --features native-oracle --bin starstream-native-oracle
"$KRS" kink compare --package starstream-interpret --definition run --corpus interpret/kink/borrowed-abi --locked
"$KRS" kink query --package starstream-interpret --definition run --corpus interpret/kink/borrowed-abi --locked
```

For the exact pinned check, copy `pinned.rs` into that checkout as `starstream-runtime/tests/krs_borrowed_abi.rs` and `native.rs` from Starstream `a34f1181765c16dbb82a1f8828bc3f9d1fcec303` as `starstream-runtime/tests/borrowed_abi_observer/mod.rs`. Set `STARSTREAM_BORROWED_ABI_FIXTURES` to this workspace's `semantics/starstream-krs/integration/kink/fixtures/host` directory and run the test in the pinned checkout.

```sh
cargo test --locked --release -p starstream-runtime --test krs_borrowed_abi \
  pinned_borrowed_abi_selects_the_matching_branch -- --exact --nocapture
```
