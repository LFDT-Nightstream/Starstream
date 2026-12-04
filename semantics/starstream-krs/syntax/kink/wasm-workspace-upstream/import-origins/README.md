# Workspace import declarations and path spans

The eight original workspaces reuse the exact sources and workspace entry paths in the [native graph snapshot corpus](../FLOW.toml).
The native observer reads each `PathImport` from the pinned compiler at Starstream `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
KRS pairs the import declaration's zero-based source ordinal and path token's half-open byte range with its resolved target in the ordinary source graph.
The ordinal counts every top-level declaration, including `contract;`. The range covers the quotes.
The observers compare one ordered edge list for each fixture-relative module, including an empty list for every zero-edge provider.
The `control/zero-workspace-edges` case uses the original `cross_contract/other.star` alone and expects the single module's edge list to be empty.

The sidecar reads the parser's typed declaration spine and path token occurrence before AST normalization.
It leaves topology, contract entries, and reachability to the existing [source graph comparison](../direct/FLOW.toml).
The existing native snapshots retain their numeric module indices.

Run from `semantics/starstream-krs` with the pinned `KRS` configured.

```sh
leaf=syntax/kink/wasm-workspace-upstream/import-origins
scratch=$(mktemp -d)
cargo build --locked --manifest-path syntax/provenance/Cargo.toml --target-dir "$scratch/build"
"$KRS" emit-k --package starstream-syntax --definition parse --ir --output "$scratch/parse"
bun typecheck/kink/upstream/checked-facts/build-native.ts "$leaf/native.rs" "$scratch/native"
export STARSTREAM_KRS_LOCATED_PARSER="$scratch/build/debug/starstream-located-parser"
export STARSTREAM_KRS_PARSE_IR="$scratch/parse/definition-ir.json"
export STARSTREAM_NATIVE_PATH_IMPORTS="$scratch/native"
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
```
