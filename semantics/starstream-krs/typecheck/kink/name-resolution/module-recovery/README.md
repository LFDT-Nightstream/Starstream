# Module body recovery

When import registration fails with a source-level diagnostic, the checker records an empty export namespace and continues with the remaining modules.
The checker publishes a module's registered declarations before visiting its bodies.
A callable or test body error leaves those declarations available to importers and sets the module's body check to failed.
The failed module's typed definitions are discarded when its body pass ends.
The graph records body and link diagnostics in traversal order, preserves the first refusal reason, and publishes a typed graph only after successful checking. [Graph rules](../../../src/module_graph.rs)

The two implementations compare the ordered, module-attributed diagnostics directly.
The native observer reads typed return mismatch, unknown import, unknown namespace, and unsigned negation diagnostics.
The KRS observer also verifies the final status, legacy first-refusal result, and presence or absence of the checked artifact. [Native observer](../module-diagnostics/native.rs) · [KRS observer](observe.ts)

| Case | Compared diagnostics |
| --- | --- |
| Original `module_body_error_keeps_local_exports_without_leaking_prelude/1` | The body mismatch in `helper.star`, then the unknown `i64` export in `main.star`. The import of `broken` resolves. |
| Valid consumer of `broken` | Only the body mismatch in `helper.star`. |
| Two dependency body errors | Both body mismatches in `helper.star` precede the unknown `i64` export in `main.star`. |
| Healthy helper and importer | An empty diagnostic list and a completed graph. |
| Original `module_does_not_export_prelude_items/2` | `UnknownNamespace(Option)` in `main.star` after checking its local `Option<i64>` annotation. |
| Original `helper_type_error_names_helper` | One unsigned negation error in `helpers/negate.star`. The import of `minus_one` resolves. |
| Original `helper_import_error_does_not_panic_importers/1` | A duplicate `ns` namespace in `helper.star`, then an unknown export `add` in `main.star`. |

The pinned native checker also places the primary source label on `1` in `-1` for `helper_type_error_names_helper`.
The graph peer checks module attribution and recovery. The source-level peer also agrees on the exact operand range after the KRS parser supplies it. [Original native test](../../../../../../starstream-to-wasm/tests/multifile.rs#L115) · [Source comparison](../../source-origins/source-comparison/README.md)

The recovery rules cover source import failures and body failures exposed by the ordinary callable and test body checkers.
The seven locked ordered diagnostic comparisons use the normal graph path. Signature registration and resource declaration recovery remain open. [Original selectors and sources](../../../diagnostics-kink/upstream/FLOW.toml) · [Recovery boundary analysis](../module-diagnostics/README.md#module-recovery-ownership)

From `semantics/starstream-krs` with `KRS` configured, use the scoped comparison.

```sh
cargo build --offline --locked -p starstream-krs --features native-oracle --bin starstream-native-oracle
"$KRS" kink compare --corpus typecheck/kink/name-resolution/module-recovery --locked
```
