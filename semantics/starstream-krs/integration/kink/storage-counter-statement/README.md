# Storage-counter transaction statement

The peers use the exact `STORAGE_COUNTER` source from Starstream revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`. [Pinned native selector](../../../../../starstream-proving-runtime/tests/runtime_e2e.rs#L1166) · [Archived source](../proof-inputs/transactions/storage-counter.star)

The native peer checks the full captured statement against the original `common::storage_counter_statement` helper.
That assertion independently binds the physical output root to the flattened Wasm values `[1, 68, 1, 55, 2]` with their original types.
The KRS peer executes the same source, then projects its observed constructor, storage writes, yield, handle receipt and method call.
Both peers replay their own statements with pinned Quint and compare two process histories, unit entry and returns, constructor argument 55, method argument 13, and slot 0 with `count = 68` and one `add` selector.
Each peer checks its own getter root and ordered ABI against its output statement. The token, signer and input UTXO collections are empty.
The optional observer argument `--detail` records each side's original identities, roots and storage fields.
The native selector's Wasm constraint check and circuit satisfaction remain pending.

Prepare the shared [pinned adapter](../minimal-method-transaction/README.md) and install the pinned Quint dependencies.
Run from `semantics/starstream-krs` with `KRS` and `STARSTREAM_MINIMAL_METHOD_QUINT_ORACLE` configured.

```sh
leaf=integration/kink/storage-counter-statement
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 1 --locked
```
