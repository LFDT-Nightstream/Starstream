# Public UTXO method handoff

The two source files are verbatim raw string contents from the target revision's native ledger tests.
The extraction compares each to the corresponding raw string from the historical census revision byte for byte.
See the [scope receipt](RECEIPT.toml) for source ranges and SHA-256s.

The KINK peer check compares the KRS checked public method declarations against the methods of the target native component's exported `counter` resource.
For independent native observation, `pinned-compile.rs` uses the original harness's parse, check, compile, and package calls with the compiler and emitter libraries from the prepared target archive.
The adapter decodes the resulting binary WIT with `wasm-tools`.
It checks the component receiver separately and projects the ordered explicit parameter names and types, result type, and resource instance name.
The `AnyUtxo` comparison checks that the native parameter is a borrow of `starstream:std/builtin.utxo` before normalizing that handle to the checked type.
The checked front end represents this concrete `Option` and `Result` in its enum vocabulary.
The projection recognizes their case names and single-payload tuple shapes on these exact source inputs.

The locked comparison uses the target archive's native libraries for both cases. The builder checks each compiler, emitter, types, and Wasm optimizer file against its Git blob and links the observed native compile entry point into a local executable.

## Scope at the ledger boundary

At the target revision, `rpc_get_utxo_wit` compiles and publishes the contract, creates a `counter` output through an admin transaction with no inputs, then requests the interface of output zero of that transaction.
The historical test initialized a genesis output and requested `genesis(0)`.
Both revisions assert the same complete textual WIT response.
The existing ledger native evidence records a passing target run for that selector.
The peer check exercises compiled method types and compilation success.
Its evidence leaves RPC reference resolution, publication and transaction acceptance, media negotiation, and the exact freestanding `starstream:ledger` response at the ledger boundary.

The `publish_unsupported_utxo_method` source compiles in both revisions.
The server's publication path derives UTXO WIT from the component and rejects the underlying resource handle in `link(other: Utxo)`.
The selector asserts the exact publication error from the client.
The peer establishes that both language paths accept the method shape and that the native component exports it.
Publication-time admissibility and its exact client-visible error remain separate ledger assertions.

The source-facing peer flow belongs under `typecheck/kink/ledger-public-methods/`.
A future policy or endpoint comparison belongs under `starstream-ledger-krs/kink/` and consumes the actual component artifact or a typed component interface with provenance.

## Reproduction

Run from `semantics/starstream-krs` with `KRS` and `wasm-tools` configured. Use the prepared archive from the pinned native core census. [Census build inputs](../../../docs/native-baseline.toml)

```sh
leaf=typecheck/kink/ledger-public-methods
bun "$leaf/build-native.ts" /path/to/pinned/Starstream
"$KRS" kink emit --corpus "$leaf"
bun progress.ts run typecheck "$leaf" compare --locked --jobs 2
```

`STARSTREAM_PINNED_COMPONENT_ORACLE` selects an existing build of the same helper. The builder compiles the scoped snapshot target without running its tests.
