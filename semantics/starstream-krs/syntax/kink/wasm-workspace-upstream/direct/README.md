# Upstream workspace graph comparisons

KINK compares the KRS and native source loaders on the eight workspaces from `starstream-to-wasm/tests/multifile` at revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
Each case reuses its native snapshot manifest's entry path, workspace mode, and complete companion file set.
The importer-relative case selects `sub/nested.star` and retains `helpers/math.star` at the workspace root. [Comparison cases](FLOW.toml) · [Native snapshot cases](../FLOW.toml)

The projection compares resolution, canonical fixture-relative paths, resolved targets, topological order, contract entries, and reachability from the selected source.
`cross_contract` includes both contract entries.
The type and code generation error fixtures still produce graphs at this stage.
The native snapshots preserve module indices and import spans, while the normalized source graph uses paths for identities. [Source graph observer](../../observe-source-graph.ts) · [Native loader](../../../../../../starstream-compiler/src/module_graph.rs)

All eight normalized graphs agree in the locked comparison.
The live native loader also reproduces all eight original graph snapshots, including their import spans. [Comparison lock](kink.lock)

Run from `semantics/starstream-krs/`.

```sh
bun progress.ts run syntax syntax/kink/wasm-workspace-upstream/direct compare --locked
```
