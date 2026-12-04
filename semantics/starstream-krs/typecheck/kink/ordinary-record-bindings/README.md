# Unannotated ordinary record bindings

These authored controls compare the canonical module checker with the native source checker at Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.

| Source control | Checked observation |
| --- | --- |
| Plain and annotated `Point { value }` | Both check and publish identical typed definitions. The binding evaluates the record once, reads the selected field, and initializes the named local. |
| Terminal `Point { value: _ }` and `Point {}` | The binding checks with no following expression. |
| Reordered labels with a wildcard and renamed local | The record field resolves by label. |
| Single-case and multi-case record variants | The single-case binding is admitted. The multi-case binding is refutable and reports `E0057`. |
| Wrong subject, unknown field, duplicate field, and missing field | Both checkers report `E0008`, `E0018`, `E0019`, and `E0020`, respectively. |

Ordinary named record bindings use the existing record-binding plan and its field, scope, and initializer checks.
The same dispatcher keeps named variant payloads on the exhaustiveness path.
The parser already distinguishes record destructuring from positional patterns, so the source and checked artifact formats require no additions.
Scalar literal patterns in record fields and unannotated public or mutable record bindings require separate grammar and planning work.
Existing annotated records and [irrefutable let-else](../irrefutable-let-else/README.md) controls retain their own evidence.

From `semantics/starstream-krs`, configure `KRS` and set `STARSTREAM_MODULE_CHECK_ORACLE` to the frozen module checker attested by the native completion census.
The observer verifies the exact executable SHA-256 recorded by the neighboring irrefutable binding corpus.

```sh
leaf=typecheck/kink/ordinary-record-bindings
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
```
