# Nested record match execution

Two authored sources check record and tuple projections in a completed checked graph and compare ordered application events from the KRS interpreter and the pinned native Wasmtime observer.

| Source | Observed native events |
| --- | --- |
| tuple-named-records | `[57,-9]`. The first row reads 5 from the alternate-spelled left record and 7 from the right record. A false left flag reaches the wildcard even when the right flag is true. |
| direct-nested-record | `[57,54]`. An alternate-spelled inner record wins on a true flag and the canonical row wins on a false flag. |

KRS validates the structural type at each projection and checks the exact declaration and tuple indices in the helper. The tuple witness requires both positions of the same tuple and the left Boolean test.

Set `STARSTREAM_NESTED_RECORD_MATCH_GUEST_NATIVE` to the frozen disclosure observer directory before running the comparison from `semantics/starstream-krs`.

```sh
leaf=interpret/kink/nested-record-match-guest
"$KRS" kink emit --corpus "$leaf" --package starstream-diagnostic-input --definition main
"$KRS" kink compare --corpus "$leaf" --jobs 1
"$KRS" kink compare --corpus "$leaf" --jobs 1 --locked
```
