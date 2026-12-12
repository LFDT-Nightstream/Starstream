# Cardano ledger interface for Starstream

[Starstream WIT bindings](starstream-wit-bindings.json) provide the checker with the source names, WIT identities, and signatures of the Cardano context functions.
The bindings follow the native [Cardano WIT interface](../../starstream-to-wasm/wit/cardano.wit).

A Cardano host supplies the values and their ledger context.
Starstream checks calls against the supplied signatures and suspends the guest at runtime until the host replies.
The [interface audit](kink/interface.ts) compares the complete binding catalog with the native WIT file.

The native compiler and Wasmtime execute context.star. The KRS guest consumes the stored checked artifact, which the adapter checks for equality. The [checked input tests](../starstream-krs/interpret/checked-inputs.test.ts) regenerate it from the same source and binding catalog.
The host view checks ordered requests, consumed results and explicit failures, remaining replies, and the final script result or trap. The adapter reconstructs process IDs and request signatures from invocation order and the fixed interface. The fixture covers both signed 64-bit endpoints, a shared queue, and failure before a malformed follow-up.
Wrong-type replies and the pending invocation queue are KRS-only. Arity refusal compares the rejection before entry. The native Store test checks that retry after a host failure refuses re-entry without consuming the next reply. A fresh Store can consume the retained reply.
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
