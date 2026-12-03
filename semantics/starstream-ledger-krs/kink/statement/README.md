# Decoded ledger statement

The native ledger returns an assembled transaction and a traced execution from the same coordination-script call. Both original two-UTXO handoff cases run with the prover argument set to `None`. The observer confirms that proof bytes and proof timings are empty, then reads the declaration in the returned traced execution. [Native ledger client](../../../../starstream-ledger/src/client/runtime/mod.rs) · [Original handoff sources](../../../starstream-krs/integration/kink/handoffs/fixtures)

The `statement` definition takes the ledger's decoded transaction, the declared input and output records, and the backend's storage commitment witnesses.

- Input positions match the loaded references in transaction order. Each input uses the storage commitment and sorted method set of the corresponding snapshot.
- Output IDs increase in statement order. An ID in the input range identifies the previous input and preserves its contract and export. A later ID identifies an output with no previous input.
- Output registration lists retain their order and multiplicity. Their set agrees with the ledger snapshot's methods. The stored contract, export, and encoded storage identify the backend witness for the output commitment.
- The declaration and the assembled transaction carry the same required signer set. The bound result keeps the transaction's ordered application events alongside the declaration.

The two native runs use the component-bound script identity and check each storage root with the ledger's production storage-root function. The native observations retain the original limb arrays. The Bun generator converts each array to the corresponding typed term with exact integers and takes the transaction contents from the existing KRS ledger client assembly. [Native observer](native-statement.rs) · [Native observations](native-observations.json) · [Client assembly cases](../client/cases)

The first case binds the survivor to input and statement output ID `0` and retains `Updated(10)`. The second binds ID `1` and retains `Updated(11)`. One negative changes only the first survivor's claimed previous-input index while retaining the actual declaration. A second supplies the alternate native encoded output and its storage witness while retaining the first declaration. The statement binding rejects the changed lineage and the changed output commitment. [Locked queries](kink.lock) · [Native lineage rule](../../../../starstream-ledger/src/client/runtime/transaction_proof.rs#L176)

Application events remain ledger transaction data. The native declaration carries script and argument commitments, UTXO data, and signers for these cases, with empty token lists. The witness relates the declaration to the transaction. Proof generation, verification, and native commitment computation belong to their respective backend boundaries.

From the ledger KRS directory, generate the cases and run the locked queries.

```sh
bun kink/statement/generate.ts
"$KRS" kink query --corpus kink/statement --locked --no-explain
```

For the native observation, copy `native-statement.rs` to `starstream-ledger/src/client/runtime/statement_scope_test.rs` in an archive of `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`. Add the test module at the end of the archive's `transaction_proof.rs` so it can call the production storage-root function.

```rust
#[cfg(test)]
#[path = "statement_scope_test.rs"]
mod statement_scope_test;
```

Set `STARSTREAM_LEDGER_STATEMENT_FIXTURES` to the absolute path of this workspace's `semantics/starstream-krs/integration/kink/handoffs/fixtures` directory. Run the selector in the archive.

```sh
cargo test --locked --release -p starstream-ledger --lib -- --exact \
  client::runtime::transaction_proof::statement_scope_test::declared_two_utxo_statements_before_proving --nocapture
```

## Native proof boundary

The proof-free selector also derives the changed output from the alternate native transaction. Both snapshots belong to the same contract and export. The native storage-root function confirms that the replacement commitment matches the alternate declaration and differs from the original.

The ignored CI selector uses the original declaration, calls the public native verifier on the proved transaction, then changes only the encoded output storage while retaining the proof. Its execution remains pending. The pinned Build workflow currently has its test steps commented out, and the proof lane has no execution receipt. [Native observer](native-statement.rs) · [Scoped CI commands and native results](native-verification.toml) · [Build workflow](../../../../.github/workflows/build.yml)
