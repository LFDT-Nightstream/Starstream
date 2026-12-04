# Annotated and modified tuple let-else execution

Three authored sources compare the joined KRS guest with a Wasmtime observer at Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.
Each source runs a refutable Boolean tuple pattern with a successful input and a fallback input.

| Source | Successful branch | Fallback branch | Native ordered events |
| --- | --- | --- | --- |
| `annotated-boolean.star` | The annotation is `(i64, bool)`. The binding returns the payload `42`. | The `false` marker returns `-17`. | `[42, -17]` |
| `mutable-boolean.star` | The mutable local starts at `37`, then an assignment adds `5`. | The `false` marker returns `-23`. | `[42, -23]` |
| `public-mutable-boolean.star` | Explicit public caller locals pass into a public tuple formal. The annotated public mutable binding starts at `15`, then an assignment adds `8`. | The `false` marker returns `-31`. | `[23, -31]` |

Both peers verify the authored fixture bytes and select the same embedded test.
KRS elaborates the ordinary module graph and reads the resulting guest’s ordered application events.
The native peer compiles and runs the same source through the pinned scalar-event observer.
The application events exercise both branch exits and assignment after a successful binding.
The checker’s admission and visibility diagnostics have their own [tuple mode corpus](../../../typecheck/kink/tuple-let-else-modes/FLOW.toml).

From `semantics/starstream-krs`, use the native observer output directory from the disclosure corpus or build it from the prepared pinned archive.

```sh
leaf=interpret/kink/tuple-let-else-modes-guest
export STARSTREAM_TUPLE_LET_ELSE_GUEST_NATIVE=/absolute/path/to/pinned/runtime-output
bun interpret/kink/disclosure-execution/build-native.ts /absolute/path/to/pinned/archive "$STARSTREAM_TUPLE_LET_ELSE_GUEST_NATIVE"
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
```
