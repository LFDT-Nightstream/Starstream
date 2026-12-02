# Internal ABI values in the guest

The source creates a UTXO, suspends it with the `Reader` ABI, and tests that ABI in a helper.
A nominal ABI value flows out of the helper through an ordinary local to another helper's ABI-typed parameter.
That helper calls the suspended resource and the exported script emits `Events.Read(43)`.

The generator passes the canonical checked module graph for the exact source to the KRS guest.
The native peer executes the same source and export and validates the application event identity.
The required KINK trace compares the scalar payload through `ApplicationEventValues`.
The other required view compares completion and its reason.
Both peers complete after the scalar observation `43`.
Both views also passed with the embedded execution adapter built from Starstream revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`. [Pinned adapter setup](../qualified-utxo/README.md#replay)
The comparison covers an internal UTXO ABI view and method dispatch.
External ABI-typed arguments, token coercion, and snapshot hydration remain open.

Set `KRS` and `STARSTREAM_NATIVE_ORACLE` to the configured executables. Run from `semantics/starstream-krs`.

```sh
corpus=interpret/kink/graph/abi-values
export STARSTREAM_NATIVE_ORACLE="$PWD/integration/kink/handoffs/native-ledger-oracle/target/debug/starstream-pinned-token-output-oracle"
bun "$corpus/generate.ts"
"$KRS" kink emit --package starstream-interpret --definition run --corpus "$corpus"
"$KRS" kink compare --package starstream-interpret --definition run --corpus "$corpus" --jobs 1 --locked
```
