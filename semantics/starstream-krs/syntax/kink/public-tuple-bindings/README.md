# Public tuple binding source AST

The required AST view compares the KRS parser with the pinned native parser at
`87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`. The projection retains tuple
pattern structure, initializer, and following statement when present. The
four public cases distinguish immutable and mutable bindings with and without
a following statement. A nested tuple and two ordinary tuple bindings cover
recursive structure and the existing private and mutable forms.

All seven cases reuse the source bytes from the
[tuple binding checker corpus](../../../typecheck/kink/upstream/diagnostics/public-disclosure-order/formal-parameters/tuple-bindings/README.md).
This comparison observes the parsed AST. The checker corpus separately
observes visibility and diagnostics.

From `semantics/starstream-krs`, use the built native oracle or set
`STARSTREAM_NATIVE_AST_ORACLE` to a pinned parser observer that supports
`--parse`.

```sh
bun progress.ts run syntax syntax/kink/public-tuple-bindings compare --locked
```
