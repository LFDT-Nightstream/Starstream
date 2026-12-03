# Annotated tuple binding source AST

The required projections compare parser admission and, for admitted sources,
the normalized AST against native Starstream at
`87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.

Eight cases distinguish private, mutable, public, and public mutable binding
modes with and without a following statement. The nested case preserves the
recursive pattern and its type annotation. Four admitted sources exercise
semantic errors independently of parsing. Two malformed cases exercise a
missing annotation or initializer.

`LetAnnotatedProduct` and `LetAnnotatedProductLast` retain the tuple pattern,
annotation, and initializer. Their mode records the visibility and mutability
keywords. The continuing form retains the following statement.

From `semantics/starstream-krs`, use the built native oracle or set
`STARSTREAM_NATIVE_AST_ORACLE` to a pinned parser observer that supports
`--parse-acceptance` and `--parse`.

```sh
bun progress.ts run syntax syntax/kink/annotated-tuple-bindings compare --locked
```
