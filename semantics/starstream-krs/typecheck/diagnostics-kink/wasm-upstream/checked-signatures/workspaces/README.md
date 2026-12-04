# Original multifile Wasm fixtures at the checker boundary

This corpus reuses the eight workspace manifests in `syntax/kink/wasm-workspace-upstream`.
All 16 source files were verified byte-for-byte against Starstream `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
The native observer runs `ModuleGraph::from_workspace` and `typecheck_modules` with the same default options as `starstream-to-wasm/tests/snapshots.rs::multifile`.
The KRS observer loads the same staged workspaces and evaluates the canonical checked graph.
The `checked-workspace-facts` projection compares the two observers in the required `original-wasm-workspace-checked-boundaries` check.

For an admitted workspace, the observation identifies every checked source module by workspace-relative path and every contract entry.
The shared signature projection compares declarations and defined callable roles, labeled parameter types in order, and result types.
Module and entry lists are sorted by path for this comparison.
For a refused workspace, the observation compares the ordered list of owning module paths and diagnostic families.
The check compares the presence of type warnings on either outcome. The pinned native and KRS warning lists are empty in all eight cases.

| Original snapshot | Checked observation |
| --- | --- |
| `multifile@cross_contract` | Two contract entries. `main.star` defines `run` and `other.star` defines `helper`, both scripts returning `i64`. |
| `multifile@cross_file_argument_label` | Refused with E0031 owned by `main.star`. The native primary label on `5` and secondary `bool` annotation label in `helpers/flags.star` require typed source origins. |
| `multifile@entry_imports_helper` | `main.star` defines script `run`. `helpers/math.star` defines `add(a: i64, b: i64) -> i64` as a helper. |
| `multifile@helper_codegen_error` | Admitted with `helpers/wide.star` containing `one` and script `wide` with 17 parameters. Native codegen's component ABI refusal points to `wide` in that helper. |
| `multifile@helper_script_exported` | One contract entry and two checked scripts, `run` in the entry and `helper_script` in `helpers/extra.star`. The `helper-script` component export is a separate native observation. |
| `multifile@helper_type_error` | Refused with E0005 owned by `helpers/negate.star`. The native primary label on the operand `1` requires typed source origins. |
| `multifile@importer_relative` | `sub/nested.star` is the contract entry and `helpers/math.star` contributes the checked helper `add`. |
| `multifile@public_utxo` | `counter.star` declares UTXO `Counter` with its constructor and public `value() -> i64`. `main.star` declares ABI `Observations`, its `Value` event, and script `run`. |

The source graph ordering, dependency edges, and exact source bodies have their own loader corpus.
Inferred expression trees, typed call sites, diagnostic labels and text, Wasm and WIT surfaces, and runtime results have separate evidence boundaries.
Comparison of the component ABI refusal in `helper_codegen_error` and its label belongs at the codegen boundary.

From `semantics/starstream-krs`, regenerate and replay the scoped comparison with the configured KRS executable:

```sh
leaf=typecheck/diagnostics-kink/wasm-upstream/checked-signatures/workspaces
bun typecheck/kink/upstream/checked-facts/build-native.ts "$leaf/../native.rs" "$leaf/../.native-oracle"
bun "$leaf/generate.ts" --check
krs kink compare --package starstream-diagnostic-input --definition main --corpus "$leaf"
krs kink compare --package starstream-diagnostic-input --definition main --corpus "$leaf" --locked
```

`STARSTREAM_CHECKED_SIGNATURES_ORACLE` can select a pinned native observer compiled with `--workspace` support.
`STARSTREAM_SOURCE_MODEL` and `STARSTREAM_CHECKER_MODEL` can select frozen syntax and checker workspaces for checkpoint replay.
