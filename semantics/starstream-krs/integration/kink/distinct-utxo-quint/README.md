# Distinct UTXO Quint replay

This leaf uses the exact `DISTINCT_UTXO_TYPES` source from Starstream revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
It covers both positive replays and the wrong-type method Quint assertion of `traced_transactions_satisfy_the_quint_specification`. [Pinned selector](../../../../../starstream-proving-runtime/tests/runtime_e2e.rs#L676) · [Archived source](../proof-inputs/transactions/distinct-utxo-types.star)

Both peers compare the allocation-ordered binding of the two nominal UTXO types, the five method calls, and their disjoint registered selectors.
Execution-only returns in `Running` with both slots live and no finalized outputs.
Full replay verifies each side's own getter against its statement, then finalizes slot 0 with `count = 12` and slot 1 with `value = 1`.
The full comparison projects the source fields. The native getter also exposes signed-64 continuation fields `yield1-v1` and `yield2-v1` for slots 0 and 1.
The optional `--detail` argument emits each side's local handles, constructor identities, argument words, and per-slot storage roots and scalar fields.

The shared native builder extracts the original `call_other_types_method` function.
For the negative case that function replaces `reset` with `finish` at both call boundaries of each already accepted execution.
Both pinned Quint runs first disable `CallMethod` at zero-based step 26.
The replay prefix binds that receiver to slot 1, whose ABI contains `reset`. The `finish` selector belongs to slot 0.
The original circuit assertion and combined selector remain pending.

Prepare the shared [pinned adapter](../minimal-method-transaction/README.md) and install the pinned Quint dependencies.
Run from `semantics/starstream-krs` with `KRS` and `STARSTREAM_MINIMAL_METHOD_QUINT_ORACLE` configured.

```sh
leaf=integration/kink/distinct-utxo-quint
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 1 --locked
```
