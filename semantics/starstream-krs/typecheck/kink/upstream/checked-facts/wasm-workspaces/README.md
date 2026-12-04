# Checked bodies of original multifile Wasm fixtures

The manifest selects the six accepted multifile workspaces from the [checked signature corpus](../../../../diagnostics-kink/wasm-upstream/checked-signatures/workspaces/README.md).
The six workspaces contain 12 source modules, 14 named routines and resource members, and two embedded tests. Each peer verifies that complete body inventory per module.
Both peers verify every source byte against Starstream `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
The native peer projects checked source modules from `typecheck_modules`. The KRS peer projects the canonical checked graph from the normal workspace checker.
Native call targets use resolved function and member IDs. KRS call targets use nominal declaration IDs. Resource call observations also check the constructor result or method receiver's concrete owner.

| Original workspace | Checked body observations |
| --- | --- |
| `cross_contract` | Both modules are contract entries. The `main.star` coordinator `run` calls `other.star` coordinator `helper`, whose body returns 9. The anonymous test calls the local coordinator and discards its result. |
| `entry_imports_helper` | Entry `run` calls `helpers/math.star` helper `add` with 2 and 40 in order. The helper adds its two formal arguments. |
| `helper_codegen_error` | Entry `run` calls `helpers/wide.star` helper `one`, which returns 1. Imported coordinator `wide` has 17 formals and returns the first. |
| `helper_script_exported` | Entry `run` calls coordinator `helper_script` in non-entry module `helpers/extra.star`. That coordinator returns 7. |
| `importer_relative` | Entry `sub/nested.star` calls `helpers/math.star` helper `add` with 1 and 2. The helper adds its two formal arguments. |
| `public_utxo` | Entry `run` calls `Counter::new` and public `Counter::value` on the concrete resource from `counter.star`. The constructor yields and the public method returns 42. The named test emits the local `main.star::Observations::Value` event with the result of the local coordinator call. |

The projection compares contract entries and the complete normalized checked bodies of every routine, resource member, and test in these inputs. It preserves ordered operands, the defining module of resolved calls and events, and test ordinals and descriptions.
Five workspaces produce six component WIT sections. The original snapshot records the component WIT, the wide script ABI refusal, and guest test outcomes at their later boundaries. [Snapshot assertion inventory](../../../../../docs/wasm-snapshot-assertion-audit.md)

From `semantics/starstream-krs`, build the pinned observer once and run the scoped leaf:

```sh
leaf=typecheck/kink/upstream/checked-facts/wasm-workspaces
bun typecheck/kink/upstream/checked-facts/build-native.ts "$leaf/../native.rs" "$leaf/../.native-oracle"
bun "$leaf/generate.ts" --check
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
```

Set `STARSTREAM_CHECKED_WORKSPACE_BODY_ORACLE` to select an existing observer with the `--workspace-bodies` mode.
