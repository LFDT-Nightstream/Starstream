# Nested record matrix hill-climb

The standalone checker uses nine source files. Eight retain exact bytes from the nested record and tuple comparisons.
The parent native receipt records admission and diagnostic expectations.
Each semantic pattern checks the completed checked artifact or the precise rejection reason.
Negative patterns rule out a published checked artifact on rejection and a missing declaration origin on these inputs.

| Mutation | Intended first witness | Expected change |
| --- | --- | --- |
| foreign-written-row-is-useless | correlated-wildcard-before-foreign | Completion becomes unreachable-pattern. |
| retain-different-explicit-head | record-alternate | Non-exhaustive-match becomes completion. |
| any-seen-names-complete-record | correlated-canonical-then-foreign-same-name-count | Non-exhaustive-match becomes completion. |
| drop-specialized-wildcard | correlated-wildcard-before-canonical | Unreachable-pattern becomes completion. |
| skip-literal-equality | duplicate-nested-integer | Unreachable-pattern becomes completion. |

Three additional Tier 1 witnesses expand the matrix paths.

| Source | Path |
| --- | --- |
| only-tuple-foreign-default | A named constructor beneath a tuple selects the matrix and the enclosing default supplies coverage. |
| mixed-record-and-tuple | The direct record and Boolean tuple siblings specialize in one row. |
| tuple-without-explicit-head | A named sibling selects the matrix while the declared tuple column has only wildcard heads. |

Run from the semantics/starstream-krs directory with the pinned KRS executable.

The selected walk uses the union of witness programs. Review the reported killers before sealing the whole leaf.

```sh
leaf=typecheck/kink/name-resolution/nested-record-field-match/hill-climb
"$KRS" kink emit --corpus "$leaf" --package starstream-typecheck --definition main
"$KRS" kink query --corpus "$leaf" --no-explain
"$KRS" kink coverage --corpus "$leaf" --tier 1 --depth 1 --output json
"$KRS" kink run --corpus "$leaf" --full --jobs 1 --compile-workers 1 \
  --only foreign-written-row-is-useless --program correlated-wildcard-before-foreign \
  --only retain-different-explicit-head --program record-alternate \
  --only any-seen-names-complete-record --program correlated-canonical-then-foreign-same-name-count \
  --only drop-specialized-wildcard --program correlated-wildcard-before-canonical \
  --only skip-literal-equality --program duplicate-nested-integer
"$KRS" kink run --corpus "$leaf" --full --jobs 1 --compile-workers 1
"$KRS" kink query --corpus "$leaf" --no-explain --locked
"$KRS" kink run --corpus "$leaf" --full --jobs 1 --compile-workers 1 --locked
```
