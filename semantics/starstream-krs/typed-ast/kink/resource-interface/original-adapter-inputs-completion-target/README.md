# Original single-file resource adapter signatures

These peers cover the 38 emitted components from `starstream-to-wasm/snapshots::inputs` at Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.
Fourteen components expose 15 local resources: 12 UTXOs and three tokens. The other 24 components have empty resource adapter sets.

The contract comparison checks each published resource's `get-storage`, `set-storage` and `upcast` signatures. It reads the selected original WIT section as typed Wasm component interface data, checks the nominal ownership and ordered parameter types prescribed in [Starstream WIT worlds](../../../../../../docs/wit-worlds.mdx), then compares those signatures with frozen native Resolve.
The WIT decoder reads the standard declarations after removing the wrapper’s external-ID annotations.

Saving borrows the local exported resource and returns its own storage record value. Restoring accepts the same record type by value, takes an additional owned context for UTXOs and returns the owned local exported resource. The import-side upcast borrows the distinct local self-import resource and returns an owned builtin resource of the same kind.
The original WIT fixes the optional adapter membership for each fixture. All 15 have an upcast and all 15 have no downcast. Downcast availability in general depends on the contract.

A separate check derives resource kind and applicability from the selected checked declarations.
Both peers verify the original source bytes and the pinned linked SHA-256 example where applicable.
Storage byte encoding and generated adapter bodies belong to physical emission.

From `semantics/starstream-krs`, configure the existing single-file Resolve observer and frozen linked example using [the pinned original observer](../../component-exports/original-named-types-completion-target/README.md).

```sh
leaf=typed-ast/kink/resource-interface/original-adapter-inputs-completion-target
krs kink emit --package starstream-diagnostic-input --definition main --corpus "$leaf"
krs kink compare --package starstream-diagnostic-input --definition main --corpus "$leaf" --jobs 2 --locked
```
