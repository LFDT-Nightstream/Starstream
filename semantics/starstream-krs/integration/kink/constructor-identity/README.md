# Constructor signature identity

The source fixture preserves `MINIMAL_METHOD_CALL` from the pinned native test harness.
The case applies the same constructor parameter and argument substitutions as `constructor_identity_distinguishes_signatures_with_equal_inline_roots`.
The exact native selector passes at Starstream `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`. [Native test](../../../../../starstream-proving-runtime/tests/runtime_e2e.rs) · [Source fixture](minimal-method-call.star)

The native observer compiles each variant, executes its coordination script under Wasmtime tracing, and reads the original `NewUtxo` arguments.
It checks that the runtime constructor identity belongs to the selected export and obtains that same export's identity with the contract digest held at zero.
The KRS observer reads the constructor's parameter types from the checked module graph and its actual arguments from the guest `Create` event, then encodes the scalar and tuple types in the native constructor identity format. [Native observer](../handoffs/native-ledger-oracle/src/constructor_identity.rs) · [KRS observer](observe.ts)

All six argument roots are `[7, 0, 0, 0]`.
The signature distinguishes the tuple from separate parameters, the wide value from a pair, and `u8` from `u32`.
Renaming a formal parameter preserves the identity.
The peer also compares each identity word and argument-root word. [KINK flow](FLOW.toml) · [Native snapshot](snapshots/native-constructor-entry-values/proving/constructor-signature-identity.json)

Run from the Starstream KRS workspace with `KRS` configured.

```sh
cargo build --offline --locked --manifest-path integration/kink/handoffs/native-ledger-oracle/Cargo.toml
bun progress.ts run integration integration/kink/constructor-identity compare --locked
```
