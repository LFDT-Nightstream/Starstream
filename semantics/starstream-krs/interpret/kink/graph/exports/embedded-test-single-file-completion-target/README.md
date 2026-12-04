# Original single-file embedded-test exports

The original `starstream-to-wasm/snapshots::inputs` selector snapshots the WIT of every accepted component at Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.
This corpus compares the complete multiset of logical test labels and function arities across all 38 accepted original sources. [Native snapshot wrapper](../../../../../../../starstream-to-wasm/tests/snapshots.rs)

| Original fixture | Test exports |
| --- | ---: |
| `effect_early_return.star` | 1 |
| `effect_outer_handler.star` | 1 |
| `effect_raise.star` | 1 |
| `effect_raise_params.star` | 2 |
| `effect_recursion.star` | 1 |
| `events.star` | 2 |
| `require_hash_preimage.star` | 3 |
| `score.star` | 1 |
| `token_attach.star` | 1 |
| `utxo_public.star` | 5 |
| Remaining accepted original sources | 0 in each of 28 components |

Both observers verify the exact source bytes before reading their artifacts.
The native observer reads Wasmtime's decoded component external IDs and the actual parameter and result counts.
The checked graph provides the original test descriptions in the selected source module.
The checker checks test bodies against Unit, and the guest linker constructs embedded routines with no parameters and a Unit result. [Checker rule](../../../../../typecheck/src/declaration.rs) · [Guest link rule](../../../../../interpret/src/link.rs)

All 18 observed exports have zero parameters and zero results.
The anonymous recursion test has an empty external label.
The projection preserves the label `Unhandled` and the apostrophe in `Public methods in another constructor's nested yield`.
The comparison lock records each of the 28 empty test sets individually.
The two original checker rejections, `utxo_impl_abi_err.star` and `utxo_storage_err.star`, have their evidence at the checker boundary. [Original checker signatures](../../../../../typecheck/diagnostics-kink/wasm-upstream/checked-signatures/README.md)

The guest outcome comparisons and multifile entry ownership have separate evidence.
Generated `testN` names, export order, and physical Core and component encodings are outside this projection. [Multifile test exports](../embedded-test-completion-target/README.md) · [Original embedded guest corpus](../../../upstream/FLOW.toml)

Run from `semantics/starstream-krs` with the prepared completion-target native archive, its Cargo artifact receipt, and its SHA-256 Wasm example.

```sh
leaf=interpret/kink/graph/exports/embedded-test-single-file-completion-target
export STARSTREAM_SINGLE_FILE_TEST_EXPORT_NATIVE=/absolute/path/to/observer-output
export STARSTREAM_COMPLETION_SHA256LIB=/absolute/path/to/frozen/sha256lib.wasm
bun "$leaf/link-native.ts" "$archive" "$cargo_artifacts" "$STARSTREAM_SINGLE_FILE_TEST_EXPORT_NATIVE"
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 3 --locked
```
