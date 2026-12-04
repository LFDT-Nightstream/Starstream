# Nested sum representations

These authored controls place an Option and a Result in a tuple field of a record.
The declared result uses a second record with same-layout user enums in that field.
The two records unify structurally in the positive case.
The two negative controls change only the integer width of the Some payload or the order of the ordinary enum's cases.

| Fixture | Native typechecker on `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a` | KRS checker |
| --- | --- | --- |
| `nested-cross-representation` | Accepted | Completed with a checked graph |
| `nested-reordered-cases` | Rejected with E0008 | Rejected with `return-mismatch` |
| `nested-wrong-width` | Rejected with E0008 | Rejected with `return-mismatch` |

The graph generator uses the Starstream syntax-to-checker handoff.
The native peer reads the same original fixture bytes and checks the generated graph's source identity before calling the native `--typecheck` observer.
The frozen-target checkpoint built that diagnostic routine with the compiler from `87d5d7ad` and reran all three inputs with a fresh comparison cache.
Its JSON outputs were byte-identical to the earlier [coordination-signature observer](../../../typed-ast/kink/coordination-signatures/README.md) built from `9a13dc8a`.
The admission projection compares the checkers' acceptance.
The checked graph pattern compares the retained Option and Result tags to the two Variant tags on the result, with the same ordered case layouts.
The mutation erases only the builtin Option representation while retaining its ordered cases and payloads.

Run from `semantics/starstream-krs` with `KRS` configured and `STARSTREAM_SCRIPT_VALUE_ORACLE` pointing to the pinned observer.

```sh
leaf=typecheck/kink/nested-sum-representations
bun "$leaf/generate.ts"
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --locked
"$KRS" kink query --corpus "$leaf" --locked
"$KRS" kink run --corpus "$leaf" --full --jobs 1 --compile-workers 1 --locked
```

## Checker publication

Before admitting closed sums inside compound results, KRS completed the positive control's type constraints and reported `unsupported` with reason `return-type` before publishing a checked graph.
Both negative controls already agreed with native rejection.
The publication rule now recursively admits closed data in tuple and record results.

The [interpreter replay](../../../interpret/kink/graph/nested-sum-representations.ts) invokes the accepted source with both case combinations and checks the returned tags and payloads.
From the same workspace, run `bun interpret/kink/graph/nested-sum-representations.ts`.
