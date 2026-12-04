# Annotated and modified structured let-else execution

Both peers execute the same authored source and the same named embedded test.
KRS elaborates the source through the ordinary module graph and projects ordered `Observations::Value` application event payloads from the typed guest.
The native peer compiles and runs the source with the scalar-event Wasmtime observer pinned at Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.

| Source | Witness | Ordered events |
| --- | --- | --- |
| `record-modes.star` | A private annotated record and a public mutable annotated record each test a named Boolean field. The mutable success arm updates the payload binding. | `[42, -17, 42, -23]` |
| `variant-modes.star` | A mutable positional payload and a public mutable annotated record payload each exercise assignment in the matching arm and a distinct fallback. | `[42, -31, 42, -41]` |
| `tuple-mode-control.star` | A byte-identical anonymous public mutable tuple from the [tuple mode guest corpus](../tuple-let-else-modes-guest/fixtures/public-mutable-boolean.star) retains its success and fallback behavior. | `[23, -31]` |

Empty ordinary records have a separate [checker peer](../../../typecheck/kink/structured-let-else-modes/README.md).
A frozen Wasmtime probe that adds an empty ordinary record reports that the physical component record type must have at least one field.

From `semantics/starstream-krs`:

```sh
leaf=interpret/kink/structured-let-else-modes
export STARSTREAM_STRUCTURED_LET_ELSE_GUEST_NATIVE=/absolute/path/to/pinned/runtime-output
bun interpret/kink/disclosure-execution/build-native.ts /absolute/path/to/pinned/archive "$STARSTREAM_STRUCTURED_LET_ELSE_GUEST_NATIVE"
"$KRS" kink compare --corpus "$leaf" --jobs 1 --locked
```
