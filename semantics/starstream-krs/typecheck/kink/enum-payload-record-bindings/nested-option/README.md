# Nested variant tests in projected record bindings

The checker compares exact frozen diagnostics for twelve source fixtures.
The companion guest corpus compares the ordered fallback and payload values on three admitted sources. [Guest corpus](../../../../interpret/kink/enum-payload-record-bindings/nested-option/FLOW.toml)

Named and positional `let-else` patterns share one fallback for a failed outer tag or nested payload test.
Plain `let` requires the whole pattern to cover the subject type.
An `Option::Some` pattern leaves `None` uncovered, while a nested single-tag enum can cover its entire domain and still bind a payload.
The error-order controls pin the relationship between fallback checking, payload checking, refutability and continuation checking.

Use the native checker and guest observer described in the [parent corpus](../README.md) and run from `semantics/starstream-krs`.

```sh
checker=typecheck/kink/enum-payload-record-bindings/nested-option
guest=interpret/kink/enum-payload-record-bindings/nested-option
"$KRS" kink compare --corpus "$checker" --locked
"$KRS" kink compare --corpus "$guest" --locked
"$KRS" kink query --corpus "$checker/hill-climb" --no-explain --locked
```
