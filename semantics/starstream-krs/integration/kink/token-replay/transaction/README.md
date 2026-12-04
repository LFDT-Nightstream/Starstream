# Minted-payment full transaction replay

This comparison covers the minted-payment transaction arm of `traced_transactions_satisfy_the_quint_specification` at Starstream revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
Both implementations use the 2,438 bytes of the original source. The shared adapter verifies the archived input against the original Rust literal and the pinned payment example. [Original selector](../../../../../../starstream-proving-runtime/tests/runtime_e2e.rs#L676) · [Archived source](../../proof-inputs/transactions/minted-payment.star)

The native harness supplies its original transaction trace and statement. KRS executes the same source, projects the guest history and uses the interleaver to build its transaction and statement.
The pinned Quint verifier checks each through its transaction completion action.
Both runs reach `Finished` after the UTXO storage read, ABI read, token storage read, coordinator finalization and transaction finish. The output cursor reaches 2. The statement has no inputs or signers and contains UTXO 0 with recipient 17 and token 0 with amount 42, owned by UTXO 0.
Each run's getter and ABI observations bind to its own statement. The compared observations use logical outputs and omit native component upcasts and machine-specific commitment words.

The parent corpus uses a formatted suffix and records its own observations. The exact archive also has a separate execution-only comparison. The same `MINT_PAYMENT` constant and entry feed the proof round trip. The aggregate's circuit assertions and the round trip's proof verification remain pending. [Parent corpus](../README.md) · [Execution-only replay](../execution-only/README.md)

Prepare the same [pinned adapter and Quint dependencies](../execution-only/README.md) once. Run from `semantics/starstream-krs` with `KRS` configured and `STARSTREAM_MINTED_EXECUTION_ORACLE` pointing to the adapter.

```sh
leaf=integration/kink/token-replay/transaction
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 1 --locked
```
