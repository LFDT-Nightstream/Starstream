# Original declared UTXO storage publication

This flow compares declared UTXO storage for all twelve original single-file components with a local UTXO.
Four originals have six user fields. The other eight have empty declarations.
The checked peer reads the nominal resource and ordered storage fields from the actual typed module.
The native peer reads the source field names and signedness from the pinned original Typed AST, then verifies the matching record under the selected component's local resource export.
The observation retains declaration order and the actual corresponding WIT field names and scalar carriers.

| Original input | Resource | Declared fields | Published user fields |
| --- | --- | --- | --- |
| `require_hash_preimage.star` | `RequireHashPreimage` | `_hash: u64` | `hash: s64` |
| `score.star` | `ScoreProgress` | `chips: u64`, `mult: u64` | `chips: s64`, `mult: s64` |
| `utxo_public.star` | `Counter` | `count: i64` | `count: s64` |
| `utxo_storage.star` | `MyUtxo` | `counter: i64`, `multiplier: i64` | `counter: s64`, `multiplier: s64` |
| `effect_outer_handler.star` | `TriggerUtxo` | Empty | Empty |
| `token_attach.star` | `Holder` | Empty | Empty |
| `utxo_fn.star`, `utxo_impl_abi.star`, `utxo_main_fn.star`, `utxo_nothing.star`, `utxo_types.star`, `yield.star` | `MyUtxo` | Empty | Empty |

The native `storage` record keeps the generated `yield: s32` field in `utxo_nothing.star` even with no source fields.
The projection checks every declared field against the actual resolved record and compares their relative order.
Native evidence identifies continuation fields separately.
Storage values, continuation slots, physical layout and indices, and adapter execution belong to other observations.
The [workspace Counter comparison](../multifile-public-utxo-completion-target/README.md) independently covers its empty declaration and constructor.

From `semantics/starstream-krs`, reuse the [pinned Resolve decoder](../../component-exports/original-named-types-completion-target/README.md) and SHA-256 Wasm library.

```sh
leaf=typed-ast/kink/resource-interface/original-utxo-storage-publication-completion-target
export STARSTREAM_AGGREGATE_TYPES_NATIVE=/absolute/path/to/pinned/observer-output
export STARSTREAM_COMPLETION_SHA256LIB=/absolute/path/to/frozen/sha256lib.wasm
krs kink emit --package starstream-diagnostic-input --definition main --corpus "$leaf"
krs kink compare --package starstream-diagnostic-input --definition main --corpus "$leaf" --jobs 2 --locked
```
