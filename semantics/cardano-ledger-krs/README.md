# Cardano ledger interface for Starstream

[Starstream WIT bindings](starstream-wit-bindings.json) provide the checker with the source names, WIT identities, and signatures of the Cardano context functions.
The bindings follow the native [Cardano WIT interface](../../starstream-to-wasm/wit/cardano.wit).

A Cardano host supplies the values and their ledger context.
Starstream checks calls against the supplied signatures and suspends the guest at runtime until the host replies.
The [interface audit](kink/interface.ts) compares the complete binding catalog with the native WIT file.

The interpreter comparison checks the same Starstream source with the KRS parser and checker, then compares guest execution with the native compiler and Wasmtime.
The cases exercise the aliased block-height call, height followed by slot, an integer above JavaScript's safe range, both signed 64-bit endpoints, and a reply queue shared by three invocations.
KINK projections compare completion and the ordered host calls and script results.
The query witnesses specify the expected operation identities, order, and exact decimal output. [Interpreter flow](kink/interpreter/FLOW.toml) · [Query patterns](kink/interpreter/EXPECTATIONS.toml) · [Source fixture](kink/context.star)

The host rejection cases use the same source to check exhaustion on the slot read and on the first height read of a later invocation. The typed guest also checks a reply of the wrong type. [Host rejection cases](kink/host-rejection/README.md)

The native reference is `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
The checked-out Cardano WIT interface and native runtime match that reference.
The legacy component comparison records the KRS interpreter, native Starstream components, and KRS-emitted components and audits emitted import signatures. Its adapter invokes the parked KRS emitter. Its scratch receipts remain available for review. [Component flow](kink/FLOW.toml) · [Component lock](kink/kink.lock)

Run from `semantics/starstream-krs`.

```sh
cargo build --locked -p starstream-krs --features native-oracle --bin starstream-native-oracle
bun ../cardano-ledger-krs/kink/interface.ts
KRS="$KRS" bun ../cardano-ledger-krs/kink/interpreter/generate.ts
KRS="$KRS" bun progress.ts run cardano-ledger-krs ../cardano-ledger-krs/kink/interpreter compare --locked
KRS="$KRS" bun progress.ts run cardano-ledger-krs ../cardano-ledger-krs/kink/interpreter query --locked
KRS="$KRS" bun ../cardano-ledger-krs/kink/host-rejection/generate.ts
KRS="$KRS" bun progress.ts run cardano-ledger-krs ../cardano-ledger-krs/kink/host-rejection compare --locked
KRS="$KRS" bun progress.ts run cardano-ledger-krs ../cardano-ledger-krs/kink/host-rejection query --locked
```

Cardano chain state and transition semantics belong to a separate ledger model.
The repository’s own ledger has a separate interface in [starstream-ledger](../../starstream-ledger/).
