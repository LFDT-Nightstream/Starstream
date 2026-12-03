# Original Option let-else fixture at runtime

Both cases use the original `let_else.star` source at Starstream revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
The generator checks that the full core WAT from the native compiler equals the original pinned snapshot section.
It checks that the printed module ends in one component-type custom section, then removes that section for the core-only Wasmtime invocation.
The executable module, including its imports, functions, and exports, is preserved. [Source](../../../../../starstream-to-wasm/tests/inputs/let_else.star) · [Original snapshot](../../../../../starstream-to-wasm/tests/snapshots/inputs@let_else.star.snap)

KRS publishes a tag-1 arm with an I64 payload binding and a default arm that explicitly returns zero.
Wasmtime receives the same inputs through the core module's `i32` tag and `i64` carrier.
Both engines return `I64(-17)` for `Some(-17)` and `I64(0)` for `None`.
These are new runtime observations of an original snapshot fixture.
The [Rust let-pattern tests](../let-patterns/README.md) have their own corpus.

Run from `semantics/starstream-krs` with `KRS` configured, the aggregate native oracle built, and the Wasmtime CLI available.
Set `STARSTREAM_NATIVE_ORACLE` or `WASMTIME` to select an existing executable.

```sh
bun interpret/kink/option-let-else/generate.ts
bun progress.ts run interpret interpret/kink/option-let-else compare --locked --jobs 2
```
