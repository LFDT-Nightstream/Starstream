# Imported Wasm in the source graph

The original `require_hash_preimage.star` imports `sha256_u64` from `../target/wasm32-unknown-unknown/release/sha256lib.wasm`. Both single-entry and workspace loading put the binary first and the source second, corresponding to native module indices `[1, 0]`. The file at `target/wasm32-unknown-unknown/release/sha256lib.wasm` is a core Wasm module. Its canonical path is the graph identity, the node retains its exact bytes, and the source is the sole contract entry. [Original source](../../../../../../starstream-to-wasm/tests/inputs/require_hash_preimage.star) · [Native loader](../../../../../../starstream-compiler/src/module_graph.rs) · [KRS graph term](../../../src/module_graph.rs)

The corpus supplies the binary as a second file in the ordinary virtual-workspace input. A third case imports the same file through paths with and without a `./` segment and observes two edges to one binary node. The projection compares the ordered paths, entries, reachable set, dependency kinds, targets, and exact binary bytes. [Cases](FLOW.toml) · [KRS loader](../../../module-graph.ts) · [Native observation](../native-module-graph.rs)

The graph loader treats the binary as a leaf. The native checker decodes WIT metadata and publishes exports in a later step. This corpus measures the source graph before that step. [Native checker](../../../../../../starstream-compiler/src/import_wasm.rs)

The native loader and original source match revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`. The observed binary has 29,066 bytes and SHA-256 `cd63cad4c4b9ac883656b7a6c24c152c82224c475cb7201ffcef696a71934889`. The flow reads the prebuilt binary at the repository path above. Build it from the repository root if needed, then run the tracked comparison from `semantics/starstream-krs/`.

```sh
cargo build --release --target wasm32-unknown-unknown -p sha256lib
bun progress.ts run syntax syntax/kink/module-graph-upstream/wasm compare --locked
```
