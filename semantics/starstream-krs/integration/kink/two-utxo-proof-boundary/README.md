# Two-UTXO proof input replay

Both peers run the exact `spend` source from `proving::two_utxo_proofs_keep_order_and_bind_each_finalized_root` at Starstream `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`. [Pinned selector](../../../../../starstream-proving-runtime/tests/runtime_e2e.rs#L963) · [Archived source](../proof-inputs/transactions/two-utxo-proof.star)

Both replay through Quint with two allocated UTXOs. Slot 1 calls `advance` and slot 0 calls `finish`.
Finalization skips consumed slot 0 before reading slot 1, whose statement output retains its allocation index and carries `value = 21`.
The native registry decode and KRS guest entries independently assign the captured histories to `Coord(1)`, `Utxo(0)` and `Utxo(1)` in process order.
The pinned native trace harness verifies the physical event chain against the decoded steps. The observer checks that the two UTXO chains differ and reports their packed owners and chains with `--detail`.
Each peer checks its own storage commitment against its survivor getter. The optional detail keeps physical and logical storage values separately.
Cold and warm proof generation, circuit reuse and ordered proof descriptors, proof serialization and verification, and rejection after swapping proof owners remain pending.

Prepare the shared [pinned adapter](../minimal-method-transaction/README.md) and install the pinned Quint dependencies.
Run from `semantics/starstream-krs` with `KRS` and `STARSTREAM_MINIMAL_METHOD_QUINT_ORACLE` configured.

```sh
leaf=integration/kink/two-utxo-proof-boundary
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 1 --locked
```
