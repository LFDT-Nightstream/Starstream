# Ordinary record Boolean let-else

Both peers run the same authored sources and named embedded tests.
The KRS peer elaborates the source through the ordinary module graph, executes the typed guest, and projects ordered `Observations::Value` i64 event payloads.
The native peer runs the same input with Wasmtime through the scalar-event observer attested at Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.

| Source | Witness | Events |
| --- | --- | --- |
| `record-boolean.star` | A named Boolean field precedes a payload binding in pattern order and follows it in declaration order. | `[42, -19]` |
| `two-fields.star` | One true and one false constraint must both hold. Each fallback control falsifies a different field. | `[51, -25, -25]` |

The scope is ordinary record patterns with immediate Boolean literals and ordinary field bindings.
Nested records and enum-record variant fields remain separate checker obligations.

From `semantics/starstream-krs`:

```sh
leaf=interpret/kink/record-let-else-guest
export STARSTREAM_RECORD_LET_ELSE_GUEST_NATIVE=/absolute/path/to/pinned/runtime-output
bun interpret/kink/disclosure-execution/build-native.ts /absolute/path/to/pinned/archive "$STARSTREAM_RECORD_LET_ELSE_GUEST_NATIVE"
"$KRS" kink compare --corpus "$leaf" --jobs 1 --locked
```
