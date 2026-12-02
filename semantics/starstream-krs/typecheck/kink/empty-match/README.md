# Checker diagnostics for parser-admitted empty matches

The modeled cases parse in pinned native Starstream and KRS.
The checker gathers constraints from the scrutinee before diagnosing an empty arm list.
A valid scrutinee gives E0027, and an invalid field access or record construction retains its earlier error.
The grouped empty-enum scrutinee also reports E0027 in both checkers.
The controls exercise empty matches as tails, local initializers, and statements followed by additional source.
The integer-range control records that native exhaustiveness is checked before later integer-literal range validation.
The nonempty arm control still checks successfully. [Parser boundary audit](../../../syntax/kink/nested-expressions/EMPTY-MATCH-AUDIT.md)

Bare qualified values and nonempty scoped block expressions remain outside the modeled scrutinee forms.
The optional comparisons retain native E0017 and E0001 for those controls.
The four cases where native consumes the empty braces as a record initializer belong to the parser corpus.

Run from `semantics/starstream-krs` with the native oracle built and `KRS` set.

```sh
bun typecheck/kink/empty-match/generate.ts --check
bun progress.ts run typecheck typecheck/kink/empty-match compare --locked
```
