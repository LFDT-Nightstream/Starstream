# Recursive binding execution

KRS and the native embedded-test observer compile and execute the same source. The required peer comparison checks the actual ordered application events. The four calls exercise a mutable nested payload, a successful nested match, a miss on the inner tag and a miss on the outer tag.

The native observer uses Starstream `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`. The [static companion](../../../../typecheck/kink/recursive-named-bindings/README.md) checks irrefutability and diagnostic order.

Run from `semantics/starstream-krs` with `STARSTREAM_CROSS_CONTRACT_EMBEDDED_ORACLE` set to the [pinned embedded-test observer](../cross-contract/embedded-observations/README.md) and KRS configured.

```sh
leaf=interpret/kink/graph/recursive-named-bindings
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --locked
```
