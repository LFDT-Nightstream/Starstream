# Ordered variant pattern mutations

This two-case corpus checks guest behavior when changing variant row ordering, nested tag selection, or the source points allocated for yields. It uses the adjacent native-backed nested-variant fixture for selection and ordering. `yield-sites.star` uses a wildcard yield followed by a later source yield to distinguish point allocation. The lifecycle projection observes the guest's actual suspension events.

| Mutation | Witness | Observed difference |
| --- | --- | --- |
| `nested-tag-match-refuses-its-payload` | `generated/execute_nested_original.toml` | The first application value changes from 17 to 2. |
| `compiled-variant-arms-reverse-source-order` | `generated/execute_nested_original.toml` | The default runs before its earlier matching row and emits 2 instead of 17. |
| `default-arm-does-not-reserve-source-yield-point` | `generated/yield-sites.toml` | The second suspension has point 1 instead of 2. Application values and completion agree. |

Run from the language semantics workspace with `KRS` set.

```sh
bun interpret/kink/graph/nested-variant-mutations/generate.ts
"$KRS" kink run --corpus interpret/kink/graph/nested-variant-mutations --full --compile-workers 1 --jobs 1 --locked --output json
"$KRS" kink query --corpus interpret/kink/graph/nested-variant-mutations --locked
"$KRS" kink coverage --corpus interpret/kink/graph/nested-variant-mutations --tier 1 --depth 1 --output json
```

The source-point comparison is guest mutation evidence. The paired native behavior and the independent hydrated resource check belong to the [adjacent guest corpus](../nested-variant-patterns/README.md).

The live locked run killed all three mutations. The direct lifecycle query also observed the later source yield at point 2.
