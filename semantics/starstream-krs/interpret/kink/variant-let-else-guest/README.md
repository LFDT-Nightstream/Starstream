# Variant let-else execution

These authored sources run both exits of a bare unit variant and a record variant let-else.
The nested positional control separately misses the inner and outer tags.
Each test emits ordered `Observations::Value(i64)` payloads.

| Source | Native observations at `583a8b25` |
| --- | --- |
| `bare-unit.star` | `[101, 17]` for the hit and fallback. The fallback reads a preceding local. |
| `record-variant.star` | `[43, -7]` for the hit and fallback. Reordered fields distinguish the selected payload from the ignored value `99`. |
| `nested-positional.star` | `[77, -51, -51]` for the hit, inner miss and outer miss. |

Both peers consume the same authored source bytes.
The KRS peer checks the ordinary module graph, selects the actual checked test, and reads the guest’s event stream.
The native peer uses the existing pinned Wasmtime scalar event observer.
The record control uses a distinct outer fallback parameter.

From `semantics/starstream-krs`, build or reuse the observer and run this leaf after the syntax and checker support for the patterns is present.

```sh
export STARSTREAM_LET_ELSE_GUEST_NATIVE=/absolute/path/to/pinned/observer-output
bun interpret/kink/disclosure-execution/build-native.ts /absolute/path/to/pinned/archive "$STARSTREAM_LET_ELSE_GUEST_NATIVE"
"$KRS" kink compare --corpus interpret/kink/variant-let-else-guest --jobs 2
```
