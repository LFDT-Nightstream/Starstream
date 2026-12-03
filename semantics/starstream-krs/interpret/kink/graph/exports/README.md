# Checked workspace exports

The [upstream multifile cases](../../../../../../starstream-to-wasm/tests/multifile.rs) supply the export and importer-relative fixtures.
The selected contract exposes its own script exports and the scripts from its reachable helper modules.
The helper's ordinary functions remain internal.
The corpus invokes the helper export directly, calls it from the importing entry, and runs a nested entry with an importer-relative path.
`embedded-tests-checked-graph` invokes the script in [a contract with an embedded test](../../fixtures/execution/test-declarations/entry-with-test.star) that imports a helper from another module with a trapping test.
KINK compares typed results with the native Wasmtime observer.

From the Starstream KRS workspace, run `bun interpret/kink/graph/exports/generate.ts` using the configured `KRS`.
With the native oracle built, run `bun progress.ts run interpret interpret/kink/graph/exports compare --locked`.
