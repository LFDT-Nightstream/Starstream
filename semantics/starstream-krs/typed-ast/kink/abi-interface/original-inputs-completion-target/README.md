# Original dynamic UTXO and effect imports

This comparison covers the complete dynamic UTXO and effect import sets of all 38 accepted single-file components in the original `snapshots::inputs` selector at Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`. [Native snapshot wrapper](../../../../../../starstream-to-wasm/tests/snapshots.rs)

| Original fixture | Dynamic UTXO imports | Effect imports |
| --- | --- | --- |
| `effect_early_return.star` | None | `foo/hello` |
| `effect_outer_handler.star` | `trigger` | `effects/hello` |
| `effect_raise.star` | None | `foo/hello` |
| `effect_raise_params.star` | None | `foo/basic`, `foo/complex` |
| `effect_recursion.star` | None | `effects/hello` |
| `if_abi.star` | `hello` | None |
| `require_hash_preimage.star` | `consume` | None |
| `score.star` | `finish`, `mult-mult`, `plus-chips`, `plus-mult` | None |
| `utxo_impl_abi.star` | `hello` | None |
| `utxo_public.star` | `extra` | None |
| `yield.star` | `foo` | None |
| Remaining accepted originals | None in each of 27 components | None in each of 27 components |

Both observers verify the exact pinned source bytes.
The checked projection derives the two import sets from declared ABI methods and effect signatures.
It retains interface and function names, ordered parameter labels and carriers, and result carriers.
For example, Score's dynamic methods retain the ABI declaration labels `chips` and `mult`.
The `complex` effect imports `in: u32` and returns `u32`.

The native observer reads the actual Wasmtime component imports.
The `s-utxo` alias must resolve to the UTXO resource declared in `starstream:std/builtin`.
Each dynamic method's first parameter must be named `self` and borrow that same resource.
The selected results are unlabelled in the original WIT.
Native WIT places dynamic methods from all source ABI declarations under `starstream:contract/dynamic-utxo`. The equality projection therefore covers the lowered import interface and signatures. Nominal source ABI ownership remains a checked-graph observation. [Native ABI lowering](../../../../../../starstream-to-wasm/src/world_spec.rs)

The original declaration-only `utxo_impl_abi.star` imports the dynamic `hello` method even though its concrete resource does not import that method.
The `events.star` fixture has an event ABI and neither selected import, and the `utxo_nothing.star` fixture has a local UTXO and neither selected import.
Both original checker rejections remain at the checker boundary. Event imports, concrete resource imports, effect-handler exports, execution, and physical component encodings have separate evidence. [Concrete UTXO imports](../../resource-interface/original-utxo-imports-completion-target/README.md) · [Event imports](../../event-interface/original-inputs-completion-target/README.md) · [Original checker signatures](../../../../typecheck/diagnostics-kink/wasm-upstream/checked-signatures/README.md)

Run from `semantics/starstream-krs` with the prepared completion-target native archive, its Cargo artifact receipt, and its SHA-256 Wasm example.

```sh
leaf=typed-ast/kink/abi-interface/original-inputs-completion-target
export STARSTREAM_ABI_IMPORT_NATIVE=/absolute/path/to/observer-output
export STARSTREAM_COMPLETION_SHA256LIB=/absolute/path/to/frozen/sha256lib.wasm
bun "$leaf/link-native.ts" "$archive" "$cargo_artifacts" "$STARSTREAM_ABI_IMPORT_NATIVE"
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 3 --locked
```
