# Linked coordination script execution

The peers use the exact embedded source from `coordination_script_transactions_prove_and_verify` at Starstream `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`. [Pinned selector](../../../../../starstream-ledger/tests/proving.rs#L501) · [Archived source](../proof-inputs/ledger-workflows/coordination-script.star)

The native peer uses the ledger client to call `example` and `again` in fresh stores with proving disabled.
The KRS peer runs the same exports and assembles the transactions with the ledger client rules. It prepares and hydrates output 0 from the first call for `again`.
Each peer links its own input digest, UTXO export, method set, storage commitment and output lineage across its two transactions.
Both compare dispatch to `accept(13)` then `accept(21)`, one coordinator and one UTXO per call, no emitted events, and the continued output's previous input index 0.
The optional observer argument `--detail` records each peer's own statement, digest, export and storage.
The native proof-free digest hashes CBOR with empty proof bytes. The KRS identity hashes the assembled logical transaction.
The release selector's proof round trips and verification after replacing the original storage or method set remain pending.

Run from `semantics/starstream-krs` with `KRS` configured and the existing `starstream-native-oracle` scheduler built.
Set `STARSTREAM_PINNED_REPO` to use a prepared pin archive or `STARSTREAM_LEDGER_COORDINATION_ORACLE` to use a prebuilt pinned observer.

```sh
leaf=integration/kink/ledger-coordination
bun integration/kink/handoffs/native-ledger-oracle/build-guest-workflow.ts coordination
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 1 --locked
```
