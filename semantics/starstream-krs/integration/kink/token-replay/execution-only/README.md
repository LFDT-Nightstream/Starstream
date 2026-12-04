# Minted-payment execution-only replay

This case isolates the minted-payment arm of `traced_transactions_satisfy_the_quint_specification` at Starstream revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
The flow uses the archived [original minted-payment source](../../proof-inputs/transactions/minted-payment.star). The adapter checks its exact bytes against the pinned payment example and the inline `MINT_PAYMENT` suffix from the original Rust harness. [Pinned selector](../../../../../../starstream-proving-runtime/tests/runtime_e2e.rs#L676)

The native arm takes the original harness's `transaction.execution` trace.
The KRS arm uses the same source and entrypoint, then projects the guest observations and schedules execution without transaction finalization.
The pinned Rust verifier runs both traces in Quint's execution mode and checks its `execution_complete` guard.
The adapter reads the ITF states emitted by that invocation. Both runs start in `Loading` and reach the terminal coordinator in `Running` with an empty call stack, no transaction entry, one token and one UTXO, and token 0 owned by UTXO 0.
The comparison also checks ordered guest events, mint amount 42, payment recipient argument 17, and the unit return. Native scalars come from the inline trace words. KRS scalars come from the guest argument observations before the projector interns them. Each replay includes its own handle operations. The comparison omits native component upcast events, which the guest projection resolves through logical aliases.

The original aggregate also verifies full transactions and runs a circuit rejection for a distinct-UTXO case. The [full-transaction comparison](../transaction/README.md) uses the same original bytes. The overall selector and its circuit assertions remain pending.

With the pinned Starstream archive, the existing handoff dependency cache, Quint installed in `starstream-interleaving-spec`, and `KRS` configured, run from `semantics/starstream-krs`.

```sh
leaf=integration/kink/token-replay/execution-only
observer=$(mktemp -d)
bun "$leaf/../minted-quint/prepare-native.ts" /path/to/pinned/Starstream "$observer"
cargo build --offline --locked --manifest-path "$observer/Cargo.toml"
export STARSTREAM_MINTED_EXECUTION_ORACLE="$observer/target/debug/starstream-pinned-minted-execution-oracle"
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 1 --locked
```

The native adapter uses the [existing pinned handoff dependency context](../../loaded-token-transfer/traced/README.md) and the unmodified harness at the target pin.
