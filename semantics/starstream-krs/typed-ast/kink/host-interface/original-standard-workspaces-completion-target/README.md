# Standard interfaces in original multifile components

This corpus covers the six emitted entries in the frozen `starstream-to-wasm/snapshots::multifile` originals.
Each program supplies the complete original workspace and selects an entry by its workspace-root-relative path.
All six entries import `starstream:std/builtin`.
Only `public_utxo/main.star` imports `starstream:std/utxo-context`.
Its checked selected graph owns the UTXO declared by `counter.star`.
The other five entries have no context import.

The [single-file cohort](../original-standard-inputs-completion-target/README.md) describes the shared WIT conformance and checked applicability projections.
The native side preserves the original full-workspace compilation order, including the separate provider entry in `cross_contract`.
The checked side selects the linked graph with no guest invocation and reads its owned modules.
The original workspaces rejected before component publication stay in their checker and ABI corpora.

From `semantics/starstream-krs`, reuse the [pinned workspace decoder](../../component-imports/original-multifile-completion-target/README.md) and `wasm-tools` for WIT parsing.

```sh
leaf=typed-ast/kink/host-interface/original-standard-workspaces-completion-target
export STARSTREAM_WORKSPACE_IMPORT_NATIVE=/absolute/path/to/pinned/workspace-decoder
krs kink emit --package starstream-diagnostic-input --definition main --corpus "$leaf"
krs kink compare --package starstream-diagnostic-input --definition main --corpus "$leaf" --jobs 1 --locked
```
