# Qualified record annotations

The fixture resolves `Shapes::Point` in an explicitly annotated local and in an imported helper's parameter.
The helper's checked import carries the structural record shape from the exact upstream `Point` declaration.
The interpreter and native Wasmtime both return `132907`.
[Checked artifact test](runtime/generate.ts) · [Runtime lock](runtime/kink.lock)

Both checkers report `E0011` when a parameter, return, or local annotation names a member that the namespace lacks.
They report `E0017` for an unknown namespace and `E0013` when a named import collides with a local function whose signature uses a qualified annotation.
[Diagnostic lock](kink.lock)

A valid `Shapes::Point` return annotation resolves in both checkers and publishes the ordered record shape. The [record-return corpus](../record-returns/README.md) checks this artifact and the value transferred to its caller.
This batch handles direct path namespaces. Generic and deeper qualified annotations need their own checked artifact witnesses.

From the Starstream KRS workspace after building the native oracle and configuring KRS:

```sh
KRS="$KRS" bun typecheck/kink/name-resolution/qualified-annotations/runtime/generate.ts
KRS="$KRS" "$KRS" kink compare --corpus typecheck/kink/name-resolution/qualified-annotations --locked
KRS="$KRS" "$KRS" kink compare --corpus typecheck/kink/name-resolution/qualified-annotations/runtime --locked
"$KRS" kink query --corpus typecheck/kink/name-resolution/qualified-annotations/runtime --locked
```
