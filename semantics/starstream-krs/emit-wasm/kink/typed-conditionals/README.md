# Typed Core Wasm conditionals

The original `if_expression.star` and `if_elseif_else.star` sources are reused byte for byte from native Starstream at `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
Both invoke `main` with no arguments, as in the existing native execution corpus.
The first returns i64 `2` through a nested conditional. The second completes with Unit after discarding an i64 in the chosen branch.

One peer executes the typed Core module in `wasm-krs:main`. Another serializes the same module to WAT and invokes its compiled bytes in Bun WebAssembly.
The interpreter executes the checked graph, and the native peer executes the pinned compiler's component in Wasmtime with the existing `CallScript` observer.
The comparison concerns signed return values and Unit completion. The native Core snapshots encode conditionals with blocks and branch instructions.

Run from `semantics/starstream-krs` with the configured KRS, the pinned Starstream native oracle in `STARSTREAM_NATIVE_ORACLE`, and `wasm-tools` available.

```sh
"$KRS" kink emit --corpus emit-wasm/kink/typed-conditionals
"$KRS" kink compare --package starstream-diagnostic-input --definition main \
  --corpus emit-wasm/kink/typed-conditionals --jobs 2 --locked
```
