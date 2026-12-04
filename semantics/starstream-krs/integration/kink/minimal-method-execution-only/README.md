# Minimal method call execution-only replay

This case covers the execution-only arm of `traced_transactions_satisfy_the_quint_specification` for the exact 370-byte minimal method call source at Starstream revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`. [Original selector](../../../../../starstream-proving-runtime/tests/runtime_e2e.rs#L676) · [Archived source](../proof-inputs/transactions/minimal-method-call.star)

The native adapter reads the original per-process capture and removes the UTXO storage getter produced by the transaction collector. It requires the execution-only scheduler to reproduce the original `transaction.execution` exactly. The KRS observer uses the same checked guest events as the full-transaction case and projects just their execution steps. The pinned execution-only scheduler and Quint verifier accept that projection independently.

The locked peer compares the ordered execution, constructor argument 55, method argument 13 and unit returns. The method selector agrees through registration, call and entry and remains enabled for UTXO 0. At coordinator return both runs are in `Running`, with an empty call stack, one live UTXO and zero finalized outputs.

The optional observer argument `--detail` records the actual handle alias, script and constructor identities, and argument words for each execution. Those values depend on the native component or the KRS projection. Full-transaction finalization has its own comparison. The aggregate selector and circuit and proof assertions remain pending. [Full-transaction comparison](../minimal-method-transaction/README.md)

Prepare the shared native adapter as described by the full-transaction case. Run from `semantics/starstream-krs` with `KRS` configured and `STARSTREAM_MINIMAL_METHOD_QUINT_ORACLE` pointing to the prepared executable.

```sh
leaf=integration/kink/minimal-method-execution-only
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 1 --locked
```
