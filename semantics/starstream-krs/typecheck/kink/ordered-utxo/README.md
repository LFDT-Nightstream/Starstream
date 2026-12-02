# Checking ordered UTXO members

The source-order acceptance view includes storage before a following method, storage after the last callable or after an ABI implementation, interleaved distinct fields, repeated empty sections, and an attempted reference to a field before declaration.
The distinct-field view compares the checked artifact for the five accepted sources.
Native checking resolves the first field reference in a repeated-name declaration to the earlier field and a later reference to the newer field. [Corpus](FLOW.toml) · [Native inference](../../../../../starstream-compiler/src/typecheck/infer.rs#L1367)

The duplicate-field identity gap compares the source check of the same exported fixture in KRS and native Starstream.
Native `--graph-check` finishes.
Native `--component-wit` reports `component:entry:module` with `record field name 'count' conflicts with previous field name 'count'`.
The KRS checker currently refuses the same source with `duplicate-storage-field`.
Supporting both checked declarations would require distinguishing the two field identities in checked storage accesses and validating the names separately when assembling the persisted component layout. [Repeated-field source](../../../syntax/kink/resource-declarations/fixtures/repeated-field-spelling.star) · [Native module observation](../../diagnostics-kink/native-diagnostics.rs#L193)

Run the locked peer comparison and the two claimed reason checks from `semantics/starstream-krs/`.

```sh
bun progress.ts run typecheck typecheck/kink/ordered-utxo compare --locked
bun progress.ts run typecheck typecheck/kink/ordered-utxo query --verify --locked
```
