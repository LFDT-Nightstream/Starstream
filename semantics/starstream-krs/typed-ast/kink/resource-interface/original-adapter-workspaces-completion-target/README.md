# Original selected workspace resource adapter signatures

These peers cover all six emitted component entries from five original `starstream-to-wasm/snapshots::multifile` workspaces at Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.
The selected `public_utxo/main.star` component owns the resource declared in imported `counter.star`. It has the three documented logical adapter signatures and has no downcast. The other five selected components have empty adapter sets.

The conformance comparison parses each selected frozen WIT section, checks prescribed type ownership and matches actual decoded native signatures.
The applicability comparison loads all original workspace files and reads the owned modules for the selected checked entry.
See the [single-file comparison](../original-adapter-inputs-completion-target/README.md) for the contract relation and its boundary.

Configure the [pinned workspace Resolve observer](../../component-imports/original-multifile-completion-target/README.md) and run from `semantics/starstream-krs`.

```sh
leaf=typed-ast/kink/resource-interface/original-adapter-workspaces-completion-target
krs kink emit --package starstream-diagnostic-input --definition main --corpus "$leaf"
krs kink compare --package starstream-diagnostic-input --definition main --corpus "$leaf" --jobs 2 --locked
```
