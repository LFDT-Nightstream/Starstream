# Original multifile host and ABI interface membership

This flow compares explicit host imports, dynamic UTXO imports, effect imports, and effect-handler exports for all six emitted entries in the frozen `starstream-to-wasm/snapshots::multifile` originals.
Each program supplies the complete original workspace and selects one entry by workspace-root-relative path.
The checked peer reads explicit host declarations, ABI methods, effect declarations, and resolved handler clauses in the selected entry's owned modules.
The pinned native peer enumerates actual import and export interfaces of the selected decoded world and verifies package ownership.

All four interface sets are empty for all six entries.
The `cross_contract` main entry still imports its separate coordinator interface, and `public_utxo` still imports its event and resource interfaces.
The standard builtin and UTXO-context interfaces, concrete resource imports, events, and coordinator imports are outside this projection.
Three original workspaces produce no component because typechecking or code generation rejects them.

The single-file [host imports](../../host-interface/original-inputs-completion-target/README.md), [dynamic UTXO and effect imports](../original-inputs-completion-target/README.md), and [effect-handler exports](../original-handler-exports-completion-target/README.md) establish the positive membership and signature evidence.
Frame and status transport, runtime behavior, and physical component encoding are separate observations.

From `semantics/starstream-krs`, reuse the [pinned workspace decoder](../../component-imports/original-multifile-completion-target/README.md).

```sh
leaf=typed-ast/kink/abi-interface/original-multifile-membership-completion-target
krs kink emit --package starstream-diagnostic-input --definition main --corpus "$leaf"
STARSTREAM_WORKSPACE_IMPORT_NATIVE=<observer-directory> \
  krs kink compare --package starstream-diagnostic-input --definition main --corpus "$leaf" --jobs 3 --locked
```
