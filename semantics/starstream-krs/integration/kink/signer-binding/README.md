# Required signers in the transaction statement

The case uses the pay-to-public-key contract and the `create` and `spend` entry scripts from the pinned native test. The native ledger client creates the output, passes its real transaction reference to `spend`, and captures the transaction and the tracing statement. [Native test](../../../../../starstream-ledger/tests/proving.rs)

The spend consumes the created output and produces zero outputs. The ledger transaction records required signer `17`, the trace carries `AssertSignedBy(17)`, and the statement carries the same signer.
The observer gives the unmodified native trace and statement to the existing Quint verifier. It then removes signer `17` from a copy of the statement and replays the same trace. Quint rejects its assertion at step index `6`. [Native snapshot](snapshots/native-signer-collection-and-replay/proving/required-signers-binding.json)

The scoped native release selector `pay_to_public_key_spend_collects_the_stored_signer` passed at revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
`pay_to_public_key_spend_proves_the_stored_signer` is a CI proof test. It verifies the proof, clears the transaction's required signers, and expects proof verification to reject the mutated transaction.
The local replay observation exercises the semantic statement binding.

## Canonical KRS handoff

The required peer check `signer-collection-and-statement` runs the exact source from the shared pinned signer helper through the native ledger and the KRS source graph, checker, interpreter and ledger client.
The fixture ends at the original final brace.
The checker resolves the standard effect import and token attachment in the full module.
The guest executes the selected `create` and `spend` exports.
The same check also runs the signer-only fixture as a focused regression. [Full source](pay-to-public-key-spend.star) · [Signer-only source](../../../typecheck/diagnostics-kink/ledger-runtime/pay-to-public-key.star) · [KINK flow](FLOW.toml)

The KRS adapter loads the signature from native ledger WIT, executes `create`, and assembles its output from the resulting live checkpoint.
It prepares that output by transaction reference and restores its stored `PublicKey` in the `spend` guest.
After a matching unit reply from the embedding, the projection places `assert_signed_by` on the hydrated UTXO and passes the signer from the actual host request to ledger assembly.
The interleaver and Quint verify the projected execution using logical identities and value labels.
Both observers also remove the signer from a copy of their statement and require Quint to reject the matching assertion on the original trace.
The peer check compares input consumption, output count, the signer values from the ledger transaction, interleaved trace and statement, and the removed signer and rejected step index from the mutated replay. [KRS observer](observe-krs.ts)

The standalone projection tests exercise isolated guest observations for process attribution, call order, deduplication, wide integer values and malformed request or reply sequences.
The KRS signer ID retains all 64 bits when it crosses the projection and ledger assembly. [Projection tests](projection.test.ts)

Run the case from the Starstream KRS workspace.

```sh
cargo build --offline --locked -p starstream-krs --features native-oracle --bin starstream-native-oracle
cargo build --offline --locked --manifest-path integration/kink/handoffs/native-ledger-oracle/Cargo.toml
bun progress.ts run integration integration/kink/signer-binding compare --locked
bun test integration/kink/signer-binding/projection.test.ts
```
