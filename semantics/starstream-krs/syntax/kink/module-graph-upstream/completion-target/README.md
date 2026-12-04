# Frozen module loader comparison

This leaf replays the seven original native module-loader inputs at Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.
It reuses the source bytes and projection from the [historical direct corpus](../direct/FLOW.toml).
The [provenance receipt](PROVENANCE.toml) records the frozen native loader, the exact fixtures and the locked replay.

| Original test | Compared result |
| --- | --- |
| `single_file_simple_chain` | The entry names the helper and both modules are reachable. |
| `workspace_deduped_shared_helper` | Two entries share one helper node. |
| `workspace_orphan_helper_loose_node` | The graph includes the orphan outside the entry's reachable set. |
| `workspace_cycle_detected` | The rejected cycle is `a.star → b.star → a.star`. |
| `reachable_from_walks_subgraph` | Entry `a.star` reaches `shared.star` and excludes `b.star`. |
| `workspace_in_memory` | The relative path resolves to `lib/math.star` and the hidden file is skipped. |
| `import_errors_point_at_the_import` | The missing `missing.star` and non-relative `lib.star` diagnostics both identify importing module `0`. |

The source-level origin comparison covers the importing module identifier.
Exact byte ranges on the import paths are outside this view.
The KRS observer independently requires that each dependency precede its importer.
The peer compares edges, entries and reachability without requiring the same order between unrelated modules.

From `semantics/starstream-krs`, set `STARSTREAM_NATIVE_ORACLE` to the `--module-graph` observer linked against the frozen Starstream compiler.
The scoped replay used the existing [native graph projection](../native-module-graph.rs) and [typed source graph adapter](../../observe-source-graph.ts).

```sh
leaf=syntax/kink/module-graph-upstream/completion-target
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked --cache "$(mktemp -d)"
```
