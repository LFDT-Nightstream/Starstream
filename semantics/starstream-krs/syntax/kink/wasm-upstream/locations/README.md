# Original Wasm fixture AST locations

The unchanged source files come from `starstream-to-wasm/tests/snapshots.rs::inputs` at Starstream `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
The native observer reads the entry program produced by `ModuleGraph::from_entry`, which is the same AST the wrapper prints in its `==== AST ====` section.
The KRS observer reads byte ranges from the definition's typed parser terms through the existing located parser bridge.
Both peers project source-ordered callable and ABI declarations. All ranges are half-open UTF-8 byte offsets.
An applicability probe ran both typed AST observers on every one of the 40 original inputs. The 35 inputs with at least one selected declaration compare 66 declaration starts, 66 declaration name ranges, 27 formal identifier ranges, and 11 ABI method name ranges.
Both observers found no selected declarations in `enum_simple.star`, `struct_definition.star`, `token_mint.star`, `utxo_nothing.star`, and `utxo_storage.star`.

The pin stores `inputs/require_hash_preimage.star` as a symlink to `examples/require_hash_preimage.star`. The flow uses those exact source bytes.
The native module graph also loads the pinned SHA-256 Wasm library from the relative path in the source. Set `STARSTREAM_UPSTREAM_SHA256LIB` when the existing library artifact is outside the repository's `target/wasm32-unknown-unknown/release` directory.
The shared fixture transport carries that dependency marker. Both observations still come from the syntax parsers.

All 66 observed native declaration ends include line feeds after the closing brace. Twenty include one line feed and 46 include two. KRS term spans end at the closing brace. The table shows representative differences.
The observer preserves both parsers' complete ranges. The locked projection compares the declaration starts and exact identifier ranges.

| Fixture | Declaration | Pinned native | KRS term |
| --- | --- | --- | --- |
| `add.star` | `add` | `[0, 51)` | `[0, 50)` |
| `multiple_functions.star` | `main` | `[0, 103)` | `[0, 101)` |
| `multiple_functions.star` | `compute` | `[103, 159)` | `[103, 158)` |
| `struct_param.star` | `total_value` | `[50, 124)` | `[50, 123)` |
| `utxo_impl_abi.star` | `MyAbi` | `[0, 38)` | `[0, 36)` |

Whole declaration ends, block, statement and expression spans, type annotation occurrences, aggregate/resource declarations and nested implementation member locations remain open in this cohort.
Comments and trailing layout require separate scanner evidence. [Source origin requirements](../../../../docs/krs-typed-source-origins.md)

Run from `semantics/starstream-krs` with `KRS` pointing to the configured pinned executable.

```sh
leaf=syntax/kink/wasm-upstream/locations
scratch=$(mktemp -d)
cargo build --locked --manifest-path syntax/provenance/Cargo.toml --target-dir "$scratch/build"
"$KRS" emit-k --package starstream-syntax --definition parse --ir --output "$scratch/parse"
bun typecheck/kink/upstream/checked-facts/build-native.ts "$leaf/native.rs" "$scratch/native"
export STARSTREAM_KRS_LOCATED_PARSER="$scratch/build/debug/starstream-located-parser"
export STARSTREAM_KRS_PARSE_IR="$scratch/parse/definition-ir.json"
export STARSTREAM_NATIVE_AST_SPANS="$scratch/native"
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
```

The following reproduces the two underlying spans for `add`.
The native observer emits `declaration` on each selected node. The located parser emits the corresponding field in `declarations`.

```sh
source=../../starstream-to-wasm/tests/inputs/add.star
"$STARSTREAM_NATIVE_AST_SPANS" "$source"
"$STARSTREAM_KRS_LOCATED_PARSER" "$STARSTREAM_KRS_PARSE_IR" add.star < "$source"
```
