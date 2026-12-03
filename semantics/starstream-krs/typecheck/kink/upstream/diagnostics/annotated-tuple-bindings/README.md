# Annotated tuple binding checker

The required peer check compares native Starstream at
`87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a` with the KRS module-graph checker.
It reuses the admitted inputs from the
[annotated tuple syntax corpus](../../../../../syntax/kink/annotated-tuple-bindings/README.md).

The eight mode and continuation cases and the nested binding are accepted by
both checkers. The private public-binding initializer gives E0045, the
initializer with the wrong element type gives E0008, and the scalar and
wrong-arity annotations give E0056.

On the nested case, the KRS observer inspects the published checked graph.
It requires one saved tuple, three distinct projected slots with types
`U8`, `Bool`, and `U16`, and a tail that reads the projected `U8`.
The native peer supplies admission and diagnostic codes.

Run from `semantics/starstream-krs` with the configured KRS and
`STARSTREAM_NATIVE_ORACLE` pointing to an observer with `--graph-check`.

```sh
bun progress.ts run typecheck typecheck/kink/upstream/diagnostics/annotated-tuple-bindings compare --locked
```
