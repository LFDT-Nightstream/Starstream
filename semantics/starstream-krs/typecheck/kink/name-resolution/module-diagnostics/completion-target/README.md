# Frozen module visibility comparison

Eleven existing source workspaces are replayed at Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.
The [parent corpus](../README.md) explains the original checks and keeps its historical lock.
This leaf uses the exact fixture files from the parent visibility and sibling recovery corpora.
The [receipt](PROVENANCE.toml) records the frozen fixture tree, native observer and new lock.

| Original selector suffix | Agreed observation |
| --- | --- |
| `module_does_not_export_prelude_items/1` | `UnknownImportName(i64)` |
| `module_does_not_reexport_imports/1` | `UnknownImportName(blockHeight)` |
| `module_does_not_reexport_imports/2` | `UnknownImportName(leaf)` |
| `duplicate_path_namespace_import_error/1` | `NamespaceAlreadyDefined(ns)` |
| `named_enum_import_and_namespace_import_collision/1` | `NamespaceAlreadyDefined(Color)` |
| `named_enum_import_and_namespace_import_collision/2` | `NamespaceAlreadyDefined(Color)` |
| `named_enum_import_and_namespace_import_collision/3` | `TypeAlreadyDefined(Color)` |
| `module_exports_all_local_definition_kinds/1` | Accepted with empty diagnostics |
| `module_does_not_export_prelude_items/2` | `UnknownNamespace(Option)` in `main.star` |
| `module_body_error_keeps_local_exports_without_leaking_prelude/1` | Return mismatch in `helper.star`, then `UnknownImportName(i64)` in `main.star` |
| `helper_import_error_does_not_panic_importers/1` | `NamespaceAlreadyDefined(ns)` in `helper.star`, then `UnknownImportName(add)` in `main.star` |

The seven original import and collision diagnostics are attributed to `main.star`.
The [ordered recovery observers](../../module-recovery/observe.ts) compare the full diagnostic list, preserving the reporting module, structured variant and offending name.
The all-local-kind control compares source admission.
Cycle detection belongs to the source module loader. [Cycle witness](../../../../../syntax/kink/module-graph-upstream/direct/FLOW.toml)

Run from `semantics/starstream-krs`.
Point `STARSTREAM_NATIVE_ORACLE` to the observer built against the receipt's frozen source pin.
The observer uses the native `--module-recovery-diagnostics` mode.
The scoped run used a thin executable linked to the pinned compiler with the [existing Rust fixture loader](../../../../../integration/src/bin/starstream-native-oracle/fixture.rs) and [projection](../native.rs).

```sh
leaf=typecheck/kink/name-resolution/module-diagnostics/completion-target
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked --cache "$(mktemp -d)"
```
