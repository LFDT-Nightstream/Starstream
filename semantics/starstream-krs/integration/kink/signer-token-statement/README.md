# Signer and token statement conformance

The source fixture runs the original payment and token contracts.
Its setup calls `send_single_token` with a detached loaded token, then saves the payment UTXO and the token's updated storage.
The `confirm_payment` entry reloads both resources and requires signer 17 through the ledger WIT import.
The token stays attached to the existing payment UTXO.
The native reference captures the component execution in Wasmtime, and the KRS observer uses canonical checked guest execution and the same transaction interleaver.

Both runs must produce the same signer set, token input, and retained token output.
Quint must accept the complete statement and trace, and reject each changed pair at its first affected action.

| Change | Rejected step |
| --- | --- |
| Remove the token storage setter and retain its getter and the statement | `BeginExecution` |
| Remove the asserted key from the statement | `AssertSignedBy` |
| Change the retained token's output ID from 0 to 1 | `GetTokenStorage` |

The pinned upstream selector builds its own trace and four-word storage values.
This corpus exercises the same replay obligations with a source-derived scalar storage field and a separate signer assertion in the coordinator.
The comparison covers the transaction statement and replay outcome. [transaction_conformance.rs](../../../../../starstream-interleaving-prover/tests/transaction_conformance.rs#L888)

Run the exact upstream Quint-only selector from Starstream revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
The pinned Quint executable can be installed under `starstream-interleaving-spec/node_modules/.bin` or available on `PATH`.

```sh
cargo test --locked --release -p starstream-interleaving-prover --test transaction_conformance \
  -- --ignored --exact signer_and_token_statement_matches_quint
```

Rebuild the scoped oracles and run the KINK corpus from `semantics/starstream-krs/`.

```sh
cargo build --offline --locked -p starstream-krs --features native-oracle --bin starstream-native-oracle
cargo build --offline --locked --manifest-path integration/kink/handoffs/native-ledger-oracle/Cargo.toml
bun progress.ts run integration integration/kink/signer-token-statement compare --locked
```
