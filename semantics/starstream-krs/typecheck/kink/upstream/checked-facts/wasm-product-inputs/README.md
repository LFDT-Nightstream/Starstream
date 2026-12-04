# Typed tuples and scalar matches in the original Wasm fixtures

Both peers check the exact `tuple.star` and `match_expression.star` source bytes from Starstream revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
The native peer uses the original selector's module-graph typechecker and the KRS peer uses the ordinary checked graph.
The observers compare one checked routine per source.

| Original fixture | Routine | Compared body facts |
| --- | --- | --- |
| `tuple.star` | `run_tuples` | Ordered calls to `sum_pair` and `nested`, both returning `i64`, and the nested tuple argument `((1, 2), true)` with exact values and checked member types |
| `match_expression.star` | `match_literal` | The checked `i64` parameter, integer discriminant `42`, branch result `1`, and fallback result `0` in order |

The shared checked-facts extractor presents KRS's lowered scalar equality branch in the same shape as the native checked match.
The source comparison leaves tuple destructuring bodies, nested variant matches, the original inference log, and emitted Wasm as separate assertions. [Original selector](../../../../../../../starstream-to-wasm/tests/snapshots.rs#L121) · [KINK lock](kink.lock)

Run from `semantics/starstream-krs` with the pinned KRS executable configured.

```sh
leaf=typecheck/kink/upstream/checked-facts/wasm-product-inputs
bun typecheck/kink/upstream/checked-facts/build-native.ts typecheck/kink/upstream/checked-facts/native.rs "$leaf/.native-oracle"
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
```
