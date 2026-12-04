# Multiple UTXO Quint replay

These cases cover both replay modes for the exact `MULTI_UTXO` branch of `traced_transactions_satisfy_the_quint_specification` at Starstream `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`. Both peers use the original source bytes. [Pinned selector](../../../../../starstream-proving-runtime/tests/runtime_e2e.rs#L676) · [Archived source](../proof-inputs/transactions/multiple-utxos.star)

The native peer uses the original trace harness. The KRS peer projects the checked guest's constructors, calls, suspension and retirement through the existing [allocation-ordered finalization feed](../utxo-finalization/README.md).
Each run binds its own received handles to allocation slots and checks native or projected method entries against those bindings.
They agree on allocations 0, 1 and 2 with initial counts 10, 20 and 30. Calls target slots 2, 0 and 1, and slot 1 is consumed.
The execution-only scheduler reproduces the native execution prefix after removing the transaction collector's two surviving getters. Quint ends at the coordinator in `Running`, with all three allocated slots and zero finalized outputs.

Full replay checks each side's getter against its own transaction statement.
The ordered scan reads slot 0 with count 11, skips consumed slot 1, and reads slot 2 with count 31.
Each surviving output has its own two ABI reads. Quint reaches `Finished` with cursor 3 and two output rows.
The optional `--detail` argument records per-peer constructor identities, local handles, argument words, and full-transaction storage roots and fields.

The aggregate selector and circuit and proof assertions remain pending.

Prepare the shared [pinned native adapter](../minimal-method-transaction/README.md) and Quint installation.
Run from `semantics/starstream-krs` with `KRS` and `STARSTREAM_MINIMAL_METHOD_QUINT_ORACLE` configured.

```sh
leaf=integration/kink/multiple-utxo-quint
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 1 --locked
```
