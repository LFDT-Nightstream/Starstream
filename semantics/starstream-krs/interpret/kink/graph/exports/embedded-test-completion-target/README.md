# Original workspace embedded-test interfaces

This leaf covers the six successful selected components from the original `starstream-to-wasm/tests/snapshots.rs::multifile` workspaces.
Both peers validate the module bytes against Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.

| Workspace | Selected source | Embedded test label |
| --- | --- | --- |
| `cross_contract` | `main.star` | Empty label from the anonymous test |
| `cross_contract` | `other.star` | No embedded test export |
| `entry_imports_helper` | `main.star` | No embedded test export |
| `helper_script_exported` | `main.star` | No embedded test export |
| `importer_relative` | `sub/nested.star` | No embedded test export |
| `public_utxo` | `main.star` | `Call a public method on an imported UTXO` |

The native observer enumerates functions with the actual Wasmtime component export external-ID prefix `starstream:test:`.
It reads each complete label and the parameter and result counts.
Both exported tests have zero parameters and zero results.

The KRS observer prepares the selected entry without running a test.
It selects linked test keys whose declaring modules belong to the prepared entry’s owned module set and joins each key back to the checked test description.
It observes the linked parameters and checks the unit return for each of the two original linked test bodies.
This is an entry-owned interface projection. Guest test invocation resolves against the broader linked callable table.

The generated native names `test1` and `test8` are recorded by the native observer as component transport metadata.
Ordinary coordinator exports and test execution have separate existing comparisons.
The original `cross_file_argument_label`, `helper_type_error` and `helper_codegen_error` workspaces have diagnostics and no component to inspect.
The matching evidence for those workspaces belongs to the checker and component ABI admission boundaries.

From `semantics/starstream-krs`, build an observer using a prepared pinned archive with cached native compiler dependencies.
The comparison requires that binary and its attestation.

```sh
leaf=interpret/kink/graph/exports/embedded-test-completion-target
export STARSTREAM_WORKSPACE_TEST_EXPORT_NATIVE=/absolute/path/to/oracle-output
bun "$leaf/build-native.ts" /absolute/path/to/pinned/archive "$STARSTREAM_WORKSPACE_TEST_EXPORT_NATIVE"
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
```
