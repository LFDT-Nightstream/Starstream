# Source origins on checker diagnostics

The checker keeps the origin of the operand of unary negation through constraint solving and validation after integer-width inference.
A located rejection publishes the primary range with the module and diagnostic reason.
An unlocated rejection still publishes the original module-level diagnostic.
Successful checks publish the same typed module graph with or without an operand annotation.
[Checker origin design](../../../docs/krs-typed-source-origins.md)

The two original graph cases use the exact source workspace of `helper_type_error_names_helper` from Starstream `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
The located fixture records the parser prototype's byte range `[28, 29)` for the operand `1` in `helpers/negate.star`.
The direct corpus starts at the normalized, typed source graph.
The source-level comparison runs the live KRS parser and checker on those same files.
[Original Rust assertion](../../../../../starstream-to-wasm/tests/multifile.rs#L115) · [Exact helper source](../../../../../starstream-to-wasm/tests/multifile/helper_type_error/helpers/negate.star) · [Source comparison](source-comparison/README.md)

The repeated-literal control checks the invalid occurrence after a legal signed occurrence and multibyte source text.
The unsigned variable control exercises the earlier constraint-time path.
The signed control compares the complete successful typed artifact.
[Patterns](PATTERNS.toml) · [Mutations](MUTATIONS.toml)

The cross-file argument case starts from the original source graph and checks the structured diagnostic for an incompatible argument.
The diagnostic retains the caller byte range, resolved imported declaration, and one-based parameter position.
The live source comparison also resolves the formal type range in the helper. [Source comparison](source-comparison/README.md)

All six programs were comparable. KINK hit all five patterns and killed all three mutations.
Tier one covered 424 of 4,311 obligations in the full graph checker, as exercised by these six cases.
[Saved query and mutation results](kink.lock)

Run from `semantics/starstream-krs` with `KRS` configured.

```sh
leaf=typecheck/kink/source-origins
"$KRS" kink query --corpus "$leaf" --locked --no-explain
"$KRS" kink coverage --corpus "$leaf" --tier 1
"$KRS" kink run --corpus "$leaf" --locked
"$KRS" compare --package starstream-typecheck --definition graph \
  "$leaf/cases/healthy-located.toml" "$leaf/cases/healthy-unlocated.toml" \
  --compare typed_module_graph
```
