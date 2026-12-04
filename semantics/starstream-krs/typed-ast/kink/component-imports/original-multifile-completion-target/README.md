# Original multifile event and coordinator imports

This flow compares all event and coordinator import interfaces for the six emitted entries of the frozen `starstream-to-wasm/snapshots::multifile` originals.
Each program preserves the complete original workspace and selects one entry by its workspace-root-relative path.
The checked peer uses the selected entry's owned modules, checked event declarations, and external coordinator bindings.
The native peer compiles the same workspace entries in the original order and reads import membership from the selected component's decoded world.

The main entry of `cross_contract` imports `starstream:contract/scripts.helper` with no arguments and one `i64` result.
The other entry and the four single-entry workspaces have no coordinator interface.
The `public_utxo` entry imports `starstream:events/observations.value(value: i64)` with no result.
The other five entries have no event interface.
`helper_script_exported` exports its linked helper script and imports no coordinator.
`importer_relative` selects `sub/nested.star` and keeps the original importer-relative helper path.

The [coordinator provider comparison](../../../../interpret/kink/graph/cross-contract/component-import/README.md) separately checks the provider digest and its export signature.
The [public UTXO resource comparison](../../resource-interface/multifile-public-utxo-completion-target/README.md) covers the constructor and source-declared storage.
The builtin and concrete resource interfaces, borrowed-handle aliases, generated continuation storage, and physical component encoding are outside this projection.
Type-rejected workspaces and the helper code-generation refusal have no emitted entry to inspect.

From `semantics/starstream-krs`, link the observer against the pinned artifacts and run the captured comparison.

```sh
corpus=typed-ast/kink/component-imports/original-multifile-completion-target
bun "$corpus/link-native.ts" <pinned-archive> <cargo-artifacts.jsonl> <observer-directory>
krs kink emit --package starstream-diagnostic-input --definition main --corpus "$corpus"
STARSTREAM_WORKSPACE_IMPORT_NATIVE=<observer-directory> \
  krs kink compare --package starstream-diagnostic-input --definition main --corpus "$corpus" --locked
```
