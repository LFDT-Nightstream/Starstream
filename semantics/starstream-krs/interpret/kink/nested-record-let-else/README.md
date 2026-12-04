# Nested record and integer field let-else guest execution

Both peers execute the same authored source and named embedded test.
KRS elaborates through the checked module graph and reads ordered `Observations::Value` events from guest execution.
The native peer runs the exact source in Wasmtime through the scalar-event observer pinned at Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.

| Source | Witness | Ordered events |
| --- | --- | --- |
| `literal-fields.star` | A decimal `i64` and hexadecimal `u8` field must both match. Each fallback falsifies one field. | `[42,-19,-19]` |
| `nested-fields.star` | A two-level path combines binary `u8` and Boolean tests with a public mutable payload and an outer binding. Fallback controls falsify one test each. | `[42,-31,-31]` |
| `bool-field-control.star` | The byte-identical ordinary Boolean record regression retains its success and fallback. | `[42,-19]` |
| `ordinary-unit-record-guest.star` | An ordinary match and a binding check the unit field and read a named sibling value. | `[42,57]` |
| `record-variant-field-guest.star` | The matching enum tag exposes its payload. The unit tag selects the fallback without accessing a payload. | `[42,-19]` |
| `record-single-variant-binding-guest.star` | Ordinary let binds a single-constructor payload and a sibling with no fallback. | `[42]` |
| `record-nested-variant-fallback-guest.star` | A matching outer and inner tag binds the payload. Either tag mismatch reaches the same fallback. | `[42,-23,-23]` |

Guest execution follows the checked record and payload projections.
The two-level fallback fixture checks each enum tag independently.

From `semantics/starstream-krs`:

```sh
leaf=interpret/kink/nested-record-let-else
export STARSTREAM_NESTED_RECORD_LET_ELSE_GUEST_NATIVE=/absolute/path/to/pinned/runtime-output
bun interpret/kink/disclosure-execution/build-native.ts /absolute/path/to/pinned/archive "$STARSTREAM_NESTED_RECORD_LET_ELSE_GUEST_NATIVE"
"$KRS" kink compare --corpus "$leaf" --jobs 1 --locked
```
