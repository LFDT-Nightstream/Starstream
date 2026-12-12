# Cardano ledger interface for Starstream

[Starstream WIT bindings](starstream-wit-bindings.json) provide the checker with the source names, WIT identities, and signatures of the Cardano context functions.
The bindings follow the native [Cardano WIT interface](../../starstream-to-wasm/wit/cardano.wit).

A Cardano host supplies the values and their ledger context.
Starstream checks calls against the supplied signatures and suspends the guest at runtime until the host replies.
The [interface audit](kink/interface.ts) compares the complete binding catalog with the native WIT file.

The interpreter comparison checks the same Starstream source with the KRS parser and checker, then compares guest execution with the native compiler and Wasmtime.
The cases exercise the aliased block-height call, height followed by slot, an integer above JavaScript's safe range, both signed 64-bit endpoints, a reply queue shared by three invocations, and host-rejection / wrong-reply-type refusals.
KINK projections compare completion, ordered host calls, and script results.
[Canonical corpus](kink/FLOW.toml) · [Patterns](kink/PATTERNS.toml) · [Mutations](kink/MUTATIONS.toml) · [Lock](kink/kink.lock) · [Source fixture](kink/context.star)

Run from `semantics/starstream-krs`:

```sh
cargo build --locked -p starstream-krs --features native-oracle --bin starstream-native-oracle
bun ../cardano-ledger-krs/kink/interface.ts
"$KRS" kink emit --corpus ../cardano-ledger-krs/kink --check
"$KRS" kink run --corpus ../cardano-ledger-krs/kink --baselines-only
"$KRS" kink compare --corpus ../cardano-ledger-krs/kink --locked --output text
"$KRS" kink query --corpus ../cardano-ledger-krs/kink --locked --no-explain
"$KRS" kink check --corpus ../cardano-ledger-krs/kink
```

Cardano chain state and transition semantics belong to a separate ledger model.
The repository’s own ledger has a separate interface in [starstream-ledger](../../starstream-ledger/).
