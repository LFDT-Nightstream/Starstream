# Named imports and lexical scope

The checked graph comparison resolves the local alias `selected` to the helper `a.star::first` and observes that declaration as the target of the checked call initializer.
The runtime comparison passes the checked graph to the interpreter and compiles the same sources independently for Wasmtime.
Executing the branch gives `27` and skipping it gives `16`. The branch initializer reads the outer parameter, its assignment reads the shadowing local, and the final addition reads the outer parameter again.
[Checked graph lock](handoff/kink.lock) · [Interpreter lock](runtime/kink.lock)

The diagnostic comparison checks the rejection family on the original spelling of an aliased import (`E0001`), two imports using the same local alias (`E0013`), and an attempt to reimport a binding from an intermediate module (`E0037`).
The last case reuses the exact file-backed sources from the compiler's `module_does_not_reexport_imports` test.
[Diagnostic lock](kink.lock) · [Upstream workspace cases](../../diagnostics-kink/upstream/FLOW.toml)

The [path-namespace corpus](path-namespace/README.md) checks qualified calls, duplicate path aliases, and namespace visibility.
The [qualified-record corpus](qualified-records/README.md) uses a record declaration from the upstream Wasm corpus.
The [qualified-annotation corpus](qualified-annotations/README.md) checks record parameters, local annotations, and return-annotation resolution.
The [record-return corpus](record-returns/README.md) checks the result artifact and the value returned to the caller.
The [named UTXO corpus](named-utxo/README.md) runs the original multifile public-method test.

From the Starstream KRS workspace after building the native oracle and configuring KRS:

```sh
KRS="$KRS" bun typecheck/kink/name-resolution/runtime/generate.ts
KRS="$KRS" "$KRS" kink compare --corpus typecheck/kink/name-resolution --locked
KRS="$KRS" "$KRS" kink compare --corpus typecheck/kink/name-resolution/handoff --locked
KRS="$KRS" "$KRS" kink compare --corpus typecheck/kink/name-resolution/runtime --locked
"$KRS" kink query --corpus typecheck/kink/name-resolution/runtime --locked
```
