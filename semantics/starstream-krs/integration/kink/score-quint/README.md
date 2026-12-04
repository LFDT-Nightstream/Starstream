# Score Quint replay

These comparisons cover both Score arms of `traced_transactions_satisfy_the_quint_specification` at Starstream `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
Both peers use the original bytes of `examples/score.star` and invoke `example`. [Pinned selector](../../../../../starstream-proving-runtime/tests/runtime_e2e.rs#L676) · [Original source](../../../../../examples/score.star)

The existing pinned adapter captures the native histories and statement. The KRS peer projects the actual constructor, first suspension, handle receipt, and three successive calls. It checks each observed write against the final checked storage.
Both peers agree on the six initial method registrations and the exact selectors and arguments for `plus_chips(42)`, `plus_mult(2)`, and `mult_mult(200)`.
Execution-only replay ends at the coordinator return with an empty call stack, one live UTXO, and no finalized outputs.
Full replay checks the getter against its own statement, reads the six ABI selectors in order, and reaches `Finished` with output 0 storing `chips = 42` and `mult = 4`.

The optional `--detail` argument emits each peer's handle alias and its own entry and constructor identities and argument words. Full replay also records the per-peer storage root and fields. Logical KRS roots and native Wasm roots have distinct representations.

The aggregate selector and its circuit and proof assertions remain pending.

Use the [shared pinned adapter](../minimal-method-transaction/README.md) and Quint installation.
Run from `semantics/starstream-krs` with `KRS` and `STARSTREAM_MINIMAL_METHOD_QUINT_ORACLE` configured.

```sh
leaf=integration/kink/score-quint
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 1 --locked
```
