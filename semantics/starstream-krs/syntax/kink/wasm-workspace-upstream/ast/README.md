# Parsed ASTs for two original diagnostic workspaces

This leaf compares the normalized parser AST for both files in the original `cross_file_argument_label` workspace and both files in `helper_type_error`.
The cases reuse the exact source files at Starstream revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
The observers are the `starstream-syntax:parse` facet and the existing native `--parse` adapter.
The [workspace loader comparison](../direct/README.md) covers import resolution and module ownership separately.

The [checker source-origin comparisons](../../../../typecheck/kink/source-origins/source-comparison/README.md) independently check the original labels.
The ranges below use half-open UTF-8 byte offsets relative to each source file.

| Original assertion | Module | Range | Source slice |
| --- | --- | --- | --- |
| E0031 primary argument label | `cross_file_argument_label/main.star` | `[103, 104)` | `5` |
| E0031 related parameter annotation | `cross_file_argument_label/helpers/flags.star` | `[145, 149)` | `bool` |
| E0005 primary operand label | `helper_type_error/helpers/negate.star` | `[28, 29)` | `1` |

These expectations come from the [original multifile snapshot](../../../../../../starstream-to-wasm/tests/snapshots/multifile@cross_file_argument_label.snap) and [helper regression](../../../../../../starstream-to-wasm/tests/multifile.rs#L115).
The AST projection omits locations.
The [typed source origins notes](../../../../docs/krs-typed-source-origins.md) describe the location transport and remaining source occurrence work.

From `semantics/starstream-krs`, replay with the existing native oracle and configured KRS executable.

```sh
leaf=syntax/kink/wasm-workspace-upstream/ast
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --locked
```
