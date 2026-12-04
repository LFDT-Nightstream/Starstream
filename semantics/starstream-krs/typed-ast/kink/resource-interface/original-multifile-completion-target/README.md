# Original multifile resource and named-type membership

This flow compares the resource and named-type membership of all six emitted entries in the frozen `starstream-to-wasm/snapshots::multifile` originals.
Each program loads the complete original workspace and selects the original entry by workspace-root-relative path.
The checked peer reads UTXO, token, aggregate, and host-type declarations from the selected entry's owned modules.
The native peer reads the selected component world assembled by the [pinned workspace decoder](../../component-imports/original-multifile-completion-target/README.md).

Only the `public_utxo` entry publishes a concrete resource.
It owns the checked `Counter` from `counter.star`, with an imported `starstream:self/counter` interface and an exported `counter` interface, each declaring a UTXO resource.
The other five entries have empty concrete resource import and export sets.
No selected entry publishes a named world-level record or variant or imports a named record or variant from a host interface.
The five original workspaces that produce components include both entries of `cross_contract`.
The two type-rejected workspaces and the helper code-generation refusal produce no component.

The [public UTXO method comparison](../multifile-public-utxo/README.md) and [constructor and declared storage comparison](../multifile-public-utxo-completion-target/README.md) establish the corresponding member and source storage evidence.
The generated `storage` record is local to the exported `counter` interface.
It and its storage adapter functions, the builtin resource interfaces, and world aliases such as `s-utxo` and `u-counter` are outside this membership projection.

From `semantics/starstream-krs`, reuse the workspace decoder built against the pinned compiler artifacts.

```sh
corpus=typed-ast/kink/resource-interface/original-multifile-completion-target
krs kink emit --package starstream-diagnostic-input --definition main --corpus "$corpus"
STARSTREAM_WORKSPACE_IMPORT_NATIVE=<observer-directory> \
  krs kink compare --package starstream-diagnostic-input --definition main --corpus "$corpus" --locked
```
