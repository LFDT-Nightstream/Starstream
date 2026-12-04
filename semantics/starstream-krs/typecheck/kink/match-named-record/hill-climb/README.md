# Named record match hill-climb

This standalone checker scope reuses five exact sources from the parent leaf.
The additional source uses two different record declaration names with identical field shapes.
The frozen checker accepts the field types and reports E0027 because the written name covers none of the declared record's domain.

| Mutation | First witness | Expected change |
| --- | --- | --- |
| `other-record-name-counts-as-wildcard` | `alternate-name-only` | E0027 becomes checker completion |
| `record-projection-uses-first-field` | `record-guest` | The checked projection of the value moves from declaration index 1 to 0 |
| `record-fields-check-before-subject` | `record-wrong-subject-before-field` | The subject mismatch becomes an unknown-field diagnostic |

The `record-guest` baseline also has a separate pinned Wasmtime comparison of its projected values.
The remaining focused claims guard both sides of field error ordering and reject a redundant canonical row.
The retained checked artifact in the run projection lets the field index mutation differ even when both checkers complete.

From `semantics/starstream-krs`, emit this leaf with `starstream-typecheck:main`, query the six claims, then run the authored mutations.
The first-witness examples can be checked individually before the six-case checkpoint.

```sh
leaf=typecheck/kink/match-named-record/hill-climb
"$KRS" kink emit --corpus "$leaf" --package starstream-typecheck --definition main
"$KRS" kink query --corpus "$leaf" --no-explain
"$KRS" kink run --corpus "$leaf" --only other-record-name-counts-as-wildcard --full --program alternate-name-only --jobs 1 --compile-workers 1
"$KRS" kink run --corpus "$leaf" --only record-projection-uses-first-field --full --program record-guest --jobs 1 --compile-workers 1
"$KRS" kink run --corpus "$leaf" --only record-fields-check-before-subject --full --program record-wrong-subject-before-field --jobs 1 --compile-workers 1
```
