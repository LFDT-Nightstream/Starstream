# Minimal method call transaction replay

This case covers the minimal method call arm of the pinned `traced_transactions_satisfy_the_quint_specification` selector at `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
Both implementations use the archived 370-byte original source, verified against `MINIMAL_METHOD_CALL` in the pinned Rust harness. [Original selector](../../../../../starstream-proving-runtime/tests/runtime_e2e.rs#L676) · [Original fixture](../proof-inputs/transactions/minimal-method-call.star)

The native observer passes its captured trace and statement to pinned Quint. The KRS observer executes the original source and projects the actual constructor, handle receipt, method call and return of the same UTXO before scheduling its transaction.
Both full replays finish with one UTXO output and no input, token or signer entries. They compare the constructor argument 55, the method argument 13, the unit returns, the ordered events and the exact method selector shared by registration, call, entry and final ABI read.
The projection models the constructor return when the observed suspension publishes its handle. The subsequent call uses the same resolved handle.
Each run verifies its own statement, constructor and script identities, and the binding of its own getter root.
The native getter exposes the component fields `yield`, `yield1`, `yield1-v1` and `yield1-v2`. The checked checkpoint has no source storage fields. The optional observer argument `--detail` records each side's original roots and fields separately.

The full upstream aggregate and the separate circuit and proof assertions are pending.

Prepare the adapter once from the verified archive and local dependency cache. Run from `semantics/starstream-krs` with Quint installed in `starstream-interleaving-spec` and `KRS` configured.

```sh
leaf=integration/kink/minimal-method-transaction
observer=$(mktemp -d)
bun "$leaf/prepare-native.ts" /path/to/pinned/Starstream "$observer"
cargo build --offline --locked --manifest-path "$observer/Cargo.toml"
export STARSTREAM_MINIMAL_METHOD_QUINT_ORACLE="$observer/target/debug/starstream-pinned-minimal-method-quint-oracle"
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 1 --locked
```
