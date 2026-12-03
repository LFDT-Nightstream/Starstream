# Resource member order

The native UTXO parser and KRS both collect storage sections, functions, and ABI implementations in source order.
Each storage section is a member, including an empty section.
The required comparisons cover acceptance on 30 inputs and AST equality on all 18 accepted inputs.
Five raw native UTXO snapshots retain every storage section and field, and the same five sources have direct KRS AST comparisons. [Native UTXO parser](../../../../../starstream-compiler/src/parser/definition/utxo.rs#L9) · [Acceptance and AST corpus](FLOW.toml) · [Native snapshots](native/FLOW.toml)

A storage field is visible to members that follow its declaration.
The forward reference fixture parses, then both checkers refuse to check it because the field is unbound.
For distinct field names, the checker gathers the storage layout in field declaration order and the checked callables in member order.
The legacy source ingestion also processes storage in declaration order. [Native inference](../../../../../starstream-compiler/src/typecheck/infer.rs#L1367) · [Checked comparisons](../../../typecheck/kink/ordered-utxo/FLOW.toml) · [Legacy execution comparison](../../../integration/kink/ordered-utxo/FLOW.toml)

The repeated-field fixture declares `count: i64` and then `count: bool`.
Both source ASTs retain those declarations, and the native checker at revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a` accepts the two methods that resolve `count` to different declarations.
Native component validation for this exported UTXO rejects the component type because the record declares `count` twice.
KRS currently refuses the source check with `duplicate-storage-field`.
Reproducing the native source result requires checked storage references that identify declarations separately from the field spelling used in the persisted layout. [Fixture](fixtures/repeated-field-spelling.star) · [Checked storage identity gap](../../../typecheck/kink/ordered-utxo/README.md)

## Token and UTXO mutation batch

Three existing UTXO sources killed the edits to nonempty storage, empty storage, and the ABI implementation keyword.
The native token snapshot archive already contained the indexed mint, mint and burn, and attach sources.
The exact originals now pass a direct parser and AST comparison.
The indexed mint source kills the indexed-field qualifier edit, and the mint and burn source kills the burn marker edit.
The final corpus preserves all twelve shared parse rejections. [Token parser](../../../../../starstream-compiler/src/parser/definition/token.rs) · [Native token snapshots](../wasm-upstream/FLOW.toml) · [Mutations](MUTATIONS.toml) · [Batch evidence](evidence.toml)

The seeded token pattern search retains a helper before indexed storage and empty storage between mint and burn.
The UTXO pattern confirms storage between the constructor and a public getter that names its field.
The added sources raise tier-1 coverage from nine to thirteen obligations in token, script, and test declarations.
Execution coverage still lists nested resource members and fields as unreached by the parser's declaration assembly.
The direct AST comparisons and patterns observe their order and kinds.
The emitted parser hash matches the four earlier syntax batches. [Template](TEMPLATES.toml) · [AST patterns](PATTERNS.toml) · [Corpus lock](kink.lock)

Run the locked comparisons from `semantics/starstream-krs/` after building the native parser observer.

```sh
bun progress.ts run syntax syntax/kink/resource-declarations compare --locked
bun progress.ts run syntax syntax/kink/resource-declarations/native compare --locked
bun progress.ts run syntax syntax/kink/resource-declarations run --locked
bun progress.ts run syntax syntax/kink/resource-declarations coverage --locked
bun progress.ts run syntax syntax/kink/resource-declarations query --verify --locked
krs kink fuzz --corpus syntax/kink/resource-declarations --template token-storage-lifecycle-order --pattern token-storage-between-helper-mint-and-burn --seed 0 --cases 8 --locked
krs kink run --corpus syntax/kink/resource-declarations --full --program utxo-storage-between-members --program utxo-repeated-empty-storage --program utxo-storage-after-abi --program token-upstream-mint --program token-upstream-mint-burn
```
