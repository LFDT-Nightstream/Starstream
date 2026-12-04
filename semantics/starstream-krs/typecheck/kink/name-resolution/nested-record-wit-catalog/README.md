# Record coverage with a typed WIT catalog

These standalone checker cases inject structural type signatures through WIT_BINDINGS.
Each case supplies a dedicated synthetic shape under the declared PublicKey catalog entry and imports it through a written alias.
MatrixFlags, MatrixPair and MatrixFlag are local names for those fixture shapes.
The real ledger package retains its own PublicKey binding and comparison.
The injected checker input carries no source declaration identity for a structural record member.

The fixed tuple case places the catalog's Boolean pair before a named record sibling.
One helper enumerates both Boolean heads of the first tuple column.
The other leaves both tuple slots untested and supplies the same named sibling.
The first uses fixed-tuple specialization and its complete signature.
The second reaches the incomplete-signature guard and uses the default column.

The missing-origin case writes the Inner constructor over a catalog tuple member with the same structural record layout.
The binder can check that layout, and the matrix requires an originating declaration name to decide constructor coverage.
The expected end reports the missing-origin reason and publishes an empty checked program.

The fixed Option cases place a catalog-backed `Option<bool>` inside the success tuple of a source-annotated `Result`.
The error arm retains its source record name.
Matching both Option tags completes the matrix. Omitting the None row reports non-exhaustiveness.
The complete case exercises structural prelude columns while the Result and record columns retain source provenance.

The plain-binding leaf uses the same catalog as the missing-origin match.
One helper projects the structural record out of the tuple before binding it. The other binds the structural record as a nested field in one pattern.
Each completes and publishes its checked helper, exercising the corresponding structural binding rule.

The representation cases supply `Variant` encodings with the same ordered names and payloads as Option and Result.
They have complete and missing-tag cases.
The checker specializes their columns by shape, like constructor matching.
The separate source-declared enum controls compare directly to the frozen compiler.

```sh
leaf=typecheck/kink/name-resolution/nested-record-wit-catalog
bun typecheck/run.ts --wit "$leaf/fixtures/fixed-option-shaped-variant.catalog.json" "$leaf/fixtures/fixed-option-in-result.star"
```

This leaf observes the injected checker boundary.
The outer Option cases exercise a different boundary.
Both component encodings supply a nested record layout without a source declaration name.
The checker rejects the named record pattern at that point in both matching and plain binding, before publishing a checked body.
Ordinary source workspaces and the real ledger WIT package keep their independent native comparisons.

```sh
leaf=typecheck/kink/name-resolution/nested-record-wit-catalog
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink query --corpus "$leaf"
"$KRS" kink coverage --corpus "$leaf" --tier 1
"$KRS" kink query --corpus "$leaf" --locked
```
