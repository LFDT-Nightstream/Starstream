# Qualified record constructors

The fixture imports the exact upstream `Point` declaration as `shapes.star` and constructs it through `Shapes::Point`.
The checked artifact retains the declared field order `x, y, w_z` and places the values `13, 29, 7` in that order after the source supplies them as `w_z, y, x`.
The KRS interpreter and native Wasmtime both return `132907`.
[Upstream declaration](../../../../../../starstream-to-wasm/tests/inputs/struct_definition.star) · [Checked artifact test](runtime/generate.ts) · [Runtime lock](runtime/kink.lock)

Both checkers report `E0016` for `Shapes::Missing` and `E0020` when `Shapes::Point {}` omits its required fields.
Path namespaces expose record declarations local to the imported module.
This corpus covers record construction and field access. The [qualified-annotation corpus](../qualified-annotations/README.md) checks parameter and local annotations. Imported resource execution needs separate witnesses.
[Diagnostic lock](kink.lock)

From the Starstream KRS workspace after building the native oracle and configuring KRS:

```sh
KRS="$KRS" bun typecheck/kink/name-resolution/qualified-records/runtime/generate.ts
KRS="$KRS" "$KRS" kink compare --corpus typecheck/kink/name-resolution/qualified-records --locked
KRS="$KRS" "$KRS" kink compare --corpus typecheck/kink/name-resolution/qualified-records/runtime --locked
"$KRS" kink query --corpus typecheck/kink/name-resolution/qualified-records/runtime --locked
```
