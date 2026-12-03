# Original return-path execution

The eight calls reproduce the original pinned Rust assertions for both branches of a conditional, three branches of an else-if chain, two match arms, and one nested block.
The generator extracts the original source string, including its leading newline, and produces a single checked graph for all eight calls.
The native peer runs the same bytes with Starstream's pinned core Wasm compiler and Wasmtime.
KINK compares the outcome and signed 64-bit result and checks the values asserted by the original test.

Use the native core observer from the [checked integer corpus](../overflow/checked-widths/README.md).
Run from `semantics/starstream-krs` with `KRS` and `STARSTREAM_NATIVE_LEDGER_ORACLE` set.

```sh
bun interpret/kink/return-paths/generate.ts
"$KRS" kink emit --package starstream-interpret --definition run --corpus interpret/kink/return-paths
bun progress.ts run interpret interpret/kink/return-paths compare --locked --jobs 1
```
