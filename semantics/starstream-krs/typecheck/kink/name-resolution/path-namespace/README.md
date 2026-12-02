# Path namespace imports

The checker resolves `North::adjust`, `South::adjust`, and `South::base` to the declarations exported by each path namespace.
The checked graph retains the fully qualified local spelling and the target module, declaration, and signature.
Bindings follow the source order of imports and the target module's local declarations.
The runtime witness calls both `adjust` declarations and the zero-argument `base`. The KRS interpreter and Wasmtime return `1327`.
[Checked artifact generator](runtime/generate.ts) · [Runtime lock](runtime/kink.lock)

The static comparison uses the compiler's exact duplicate path namespace test and checks diagnostic `E0063`.
It also rejects `Mid::leaf()` with `E0001` when `Mid` imports the function from a different module.
This corpus covers direct callable members. The [qualified-record corpus](../qualified-records/README.md) checks the same lookup for record constructors. Qualified annotations and resource references, WIT namespaces, and collisions with built-in or generated namespaces remain separate.
[Diagnostic lock](kink.lock)

From the Starstream KRS workspace after building the native oracle and configuring KRS:

```sh
KRS="$KRS" bun typecheck/kink/name-resolution/path-namespace/runtime/generate.ts
KRS="$KRS" "$KRS" kink compare --corpus typecheck/kink/name-resolution/path-namespace --locked
KRS="$KRS" "$KRS" kink compare --corpus typecheck/kink/name-resolution/path-namespace/runtime --locked
"$KRS" kink query --corpus typecheck/kink/name-resolution/path-namespace/runtime --locked
```
