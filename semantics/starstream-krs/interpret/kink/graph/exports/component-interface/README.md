# Coordinator exports of upstream multifile components

This leaf compares the full set of freestanding coordinator function exports for the six successful component entries in the original `starstream-to-wasm/tests/snapshots/multifile` workspaces. Each peer first checks the original module bytes against Starstream `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.

The KRS projection reads the selected entry’s linked interpreter export map, joins each export to its checked declaration, and uses the typed AST component-spelling rules. The native projection reads the actual Wasmtime component type after compiling entries in the original test’s dependency-first order. It excludes embedded tests by their native external identifier and excludes nested interfaces. Each row compares export name and ordered logical parameter and result types.

| Workspace and entry | Coordinator exports |
| --- | --- |
| `cross_contract/main.star` | `run` |
| `cross_contract/other.star` | `helper` |
| `entry_imports_helper/main.star` | `run` |
| `helper_script_exported/main.star` | `helper-script`, `run` |
| `importer_relative/sub/nested.star` | `run` |
| `public_utxo/main.star` | `run` |

All seven exports have no parameters and one `i64` result. These observations cover selected-entry visibility and the scalar signatures in these sources. Component imports, resource interfaces, embedded execution, the complete WIT and KRS Wasm emission are outside this leaf.

From `semantics/starstream-krs`, use an existing exact-pin native observer or build it from a prepared pinned archive with cached snapshot dependencies.

```sh
leaf=interpret/kink/graph/exports/component-interface
export STARSTREAM_MULTIFILE_COORDINATOR_EXPORT_ORACLE=/absolute/path/to/observe-coordinators
bun "$leaf/build-native.ts" /absolute/path/to/pinned/archive "$STARSTREAM_MULTIFILE_COORDINATOR_EXPORT_ORACLE"
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
```
