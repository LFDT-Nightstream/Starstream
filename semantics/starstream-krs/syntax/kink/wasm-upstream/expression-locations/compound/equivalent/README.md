# Equivalent binary and chained call ranges

This comparison uses the exact eight applicable single-file Wasm snapshot inputs at Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.
The native parser supplies structured `Expr` ranges and the KRS parser supplies typed occurrence ranges.
Each observer independently selects binary expressions immediately followed by `)`, `,` or `;`, and call receivers whose closing `)` is immediately followed by `.`.
The peers compare the owning body, expression form, operator and exact half-open byte range.

The 17 ranges comprise 16 binary occurrences and the `Counter::new()` receiver at `[1314, 1328)` in `utxo_public.star`.
The selection was checked on both observers' saved records for all 40 inputs.
The [occurrence audit](AUDIT.toml) records each selected range, its KRS path and the four measured equal binary ranges outside this projection.
The [integer right-edge comparison](../literal-right-edge/README.md) covers those four ranges.
The [compound census](../AUDIT.toml) retains the 38 different trailing-padding ranges and the method-head, yield and public-method brace wrapper boundaries.

The original Rust AST Debug snapshots also assert names and literals.
The [atomic](../../completion-target/README.md) and [token-body](../../token-bodies/README.md) peers cover all 97 integer and Boolean expression ranges and 87 bare-read identifier ranges.
Among the 87 bare-read wrappers, native has 43 ranges identical to the identifier and 44 wider ranges.
The [qualified](../../qualified/README.md) comparison covers the 38 identifier components of 19 paths.
All 70 bare callee identifier ranges, 21 member identifier ranges, six yield ABI identifiers, two `if … is …` identifiers and both `error` expression ranges can be observed from typed fields.
Those fields need a separate projection.
The existing projections compare structured values and offsets. Rust Debug wrappers, punctuation and indentation belong to the native snapshot rendering.
Native-compatible padded expression ranges require the [scanner layout interface](../../../../../../docs/krs-typed-source-origins.md).
The [method-head and standalone-yield comparison](../method-yield-core/README.md) covers the direct unpadded child occurrences.

Use the frozen native expression observer, located KRS parser and parser IR from the [compound comparison](../README.md).
The hash-preimage input uses the same pinned `sha256lib.wasm` and original source symlink.

```sh
leaf=syntax/kink/wasm-upstream/expression-locations/compound/equivalent
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
```
