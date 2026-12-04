# Original named WIT aggregate types

This leaf compares the checked source declarations and the named aggregate types published in WIT for all 38 accepted original `snapshots::inputs` components at Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`. [Native snapshot wrapper](../../../../../../starstream-to-wasm/tests/snapshots.rs)

| Exact original source | Named declarations in the native WIT world |
| --- | --- |
| `enum.star` | Variant `foo` |
| `enum_simple.star` | Variant `message` |
| `match_expression.star` | Record `ctx`, variants `thing`, `foo`, `message` |
| `option_result.star` | Record `thing` |
| `struct_definition.star` | Record `point` |
| `struct_param.star` | Record `item` |

The six positive fixtures expose four records and five variants.
The other 32 accepted entries publish no named aggregate types.
In particular, `import_public_key.star` uses an imported record alias, and `let_else.star` uses a builtin option in a callable signature.
The two original checker rejections have their evidence at the checker boundary. [Original checker signatures](../../../../typecheck/diagnostics-kink/wasm-upstream/checked-signatures/README.md)

The declared view retains the source names, ordered field and case labels, and checked payload shapes.
The published view compares the native WIT names and ordered component shapes.
For example, the checked `Message::Point` case in `match_expression.star` has named `x` and `y` fields.
Its published `point` case has a positional `tuple<s64, s64>` payload.
The comparison retains both observations alongside empty payloads, singleton tuples and nested aggregate shapes. [Native component type conversion](../../../../../../starstream-to-wasm/src/lib.rs)

The native adapter uses the same pinned WIT decoder as the original snapshot wrapper.
The decoder represents world-level type declarations in its world import table.
The projection selects world-owned named records and variants from that table.
Callable exports, imported aliases, nested nominal alias identity, type indices, and generated resource storage are separate observations.

Run from `semantics/starstream-krs` with the prepared completion-target native archive, its Cargo artifact receipt, and its SHA-256 Wasm example.

```sh
leaf=typed-ast/kink/component-exports/original-named-types-completion-target
export STARSTREAM_AGGREGATE_TYPES_NATIVE=/absolute/path/to/observer-output
export STARSTREAM_COMPLETION_SHA256LIB=/absolute/path/to/frozen/sha256lib.wasm
bun "$leaf/link-native.ts" "$archive" "$cargo_artifacts" "$STARSTREAM_AGGREGATE_TYPES_NATIVE"
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 3 --locked
```
