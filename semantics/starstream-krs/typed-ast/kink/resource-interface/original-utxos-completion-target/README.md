# Original single-file UTXO exports

The `snapshots::inputs` wrapper snapshots WIT decoded from the completed native component.
Twelve original components expose a local UTXO resource at Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.
The original `empty.star` component supplies a control with no UTXO interface.
[Original native wrapper](../../../../../../starstream-to-wasm/tests/snapshots.rs)

| Original source | UTXO interface | Constructors | Methods |
| --- | --- | --- | --- |
| `effect_outer_handler.star` | `trigger-utxo` | `new` | `trigger` |
| `empty.star` | None | None | None |
| `require_hash_preimage.star` | `require-hash-preimage` | `create` | `consume` |
| `score.star` | `score-progress` | `new` | `finish`, `mult-mult`, `plus-chips`, `plus-mult` |
| `token_attach.star` | `holder` | `new` | None |
| `utxo_fn.star` | `my-utxo` | `hello-utxo` | None |
| `utxo_impl_abi.star` | `my-utxo` | None | `hello` |
| `utxo_main_fn.star` | `my-utxo` | `hello-utxo` | None |
| `utxo_nothing.star` | `my-utxo` | None | None |
| `utxo_public.star` | `counter` | `new`, `other` | `add`, `advance`, `extra` |
| `utxo_storage.star` | `my-utxo` | `increment`, `increment-mult` | None |
| `utxo_types.star` | `my-utxo` | None | None |
| `yield.star` | `my-utxo` | `hello-utxo` | `foo` |

Each peer verifies the source bytes at the pinned revision.
The KRS peer reads the checked UTXO declarations, constructors, public methods and ABI implementations.
The native peer reads the actual component interfaces through Wasmtime and verifies that an exported method borrows its interface's own resource and an exported constructor returns an owned handle to that same nominal resource.
It verifies the standard UTXO context before removing that transport argument.
The equality projection retains the interface and member names, member role, ordered explicit parameter labels and types, and results.
For example, the exported Score implementation uses the labels `chips2` and `mult2`.

The native observer also checks that the matching local import has distinct resource identity and that each imported member has the same logical signature as the corresponding export.
Actual ABI import membership has separate applicability. The original `utxo_impl_abi.star` component exports `hello` while its concrete import resource contains no methods.
Continuation storage, compiler-generated storage adapters, upcasts, dynamic ABI imports and physical component layout are separate observations.
The `Holder` export in `token_attach.star` is scoped to the UTXO; its token interface has a [separate comparison](../original-tokens-completion-target/README.md).

Run from `semantics/starstream-krs` with the prepared native snapshot archive, its Cargo artifact receipt, and its SHA-256 Wasm example.

```sh
leaf=typed-ast/kink/resource-interface/original-utxos-completion-target
export STARSTREAM_UTXO_INTERFACE_NATIVE=/absolute/path/to/observer-output
export STARSTREAM_COMPLETION_SHA256LIB=/absolute/path/to/frozen/sha256lib.wasm
bun "$leaf/link-native.ts" "$archive" "$cargo_artifacts" "$STARSTREAM_UTXO_INTERFACE_NATIVE"
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
```
