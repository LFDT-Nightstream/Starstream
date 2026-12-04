# Original effect-handler exports

This corpus compares complete effect-handler export membership and logical signatures across the 38 accepted single-file components in the original `snapshots::inputs` selector at Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`. [Native snapshot wrapper](../../../../../../starstream-to-wasm/tests/snapshots.rs)

| Exact original source | Exported handlers and logical payloads |
| --- | --- |
| `effect_early_return.star` | `foo/hello`, no arguments or result |
| `effect_outer_handler.star` | `effects/hello`, no arguments or result |
| `effect_raise.star` | `foo/hello`, no arguments or result |
| `effect_raise_params.star` | `foo/basic`, no arguments or result. `foo/complex(in: u32) -> u32`. |
| `effect_recursion.star` | `effects/hello`, no arguments or result |
| Remaining accepted originals | Empty sets in each of 33 components |

Both peers verify the original source bytes.
The checked observer finds every handler clause in the selected source module, resolves it against its effect declaration, and verifies the parameter and result carriers.
The exported logical signature uses the declaration's argument labels.
Repeated clauses for the same ABI-qualified effect contribute one member. The two `Hello` clauses in `effect_recursion.star` demonstrate this deduplication.

The pinned decoder reads real exports owned by a `starstream:effect-handler/<abi>` interface and verifies their matching `starstream:effects/<abi>` import signatures.
It checks the leading `frame-id: u32` argument and the native status carrier before comparing the logical signature.
A Unit handler returns the `u8` status carrier. A handler with a result wraps that payload as the second element of the status/result tuple.
The comparison retains logical argument labels and carriers and compares the logical payload result.
The event-only original `events.star` has no handler export, and the two rejected sources retain checker evidence. [Native handler lowering](../../../../../../starstream-to-wasm/src/lib.rs) · [Effect imports](../original-inputs-completion-target/README.md)

Runtime frame identifiers, the meanings of numeric status values, dispatch ordering, and physical component encoding have separate scope.

Use the existing completion-target decoder and frozen SHA-256 library. No native link is needed for this comparison. [Existing decoder](../../component-exports/original-named-types-completion-target/README.md)

```sh
leaf=typed-ast/kink/abi-interface/original-handler-exports-completion-target
export STARSTREAM_AGGREGATE_TYPES_NATIVE=/absolute/path/to/pinned/decoder
export STARSTREAM_COMPLETION_SHA256LIB=/absolute/path/to/frozen/sha256lib.wasm
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 3 --locked
```
