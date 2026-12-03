# Wrapping arithmetic across all integer widths

This corpus covers all 30 calls in `test_unchecked_arithmetic_wraps_for_every_width` at Starstream revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`. [Original test](../../../../../../starstream-to-wasm/tests/overflow.rs)

Every case explicitly disables overflow checking in the interpreter.
The native observer compiles the same source to core Wasm with `check_overflows = false` and calls the original export with Wasmtime.
The comparisons check exact signed and unsigned results for wrapping addition, subtraction, and negation.
They also cover `MIN / -1` at `i8` and `i16`, and the original signed division and remainder cases with arguments `(-3, 16)`.
The upstream selector omits `MIN / -1` at `i32` and `i64` because those Wasm instructions trap.

The generator verifies each source against the pinned Rust recipe.
It reuses the checked graph from the checked-arithmetic corpora when the graph matches the width's declarations and operation bodies.
It checks the source afresh if that artifact is unavailable or its shape differs.
The checked interpreter definition receives the wrapping policy at invocation time, so all cases reuse the same definition.

Run from `semantics/starstream-krs` with `KRS` set to the configured executable.

```sh
cargo build --offline --locked --jobs 2 --manifest-path integration/kink/handoffs/native-ledger-oracle/Cargo.toml
bun interpret/kink/overflow/wrapping-widths/generate.ts
"$KRS" kink emit --corpus interpret/kink/overflow/wrapping-widths
bun progress.ts run interpret interpret/kink/overflow/wrapping-widths compare --locked --jobs 2
```

Set `STARSTREAM_NATIVE_LEDGER_ORACLE` to replay against a separately built observer at the pinned native revision.
