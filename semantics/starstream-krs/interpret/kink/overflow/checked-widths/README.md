# Checked arithmetic across the remaining widths

This corpus covers 91 original calls from `test_overflow_traps_for_every_width` at Starstream revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
There are 16 calls per signed width and nine per unsigned width.
Together with the separately locked `u64` cohort, these cases cover all 100 calls in the selector. [Original test](../../../../../../starstream-to-wasm/tests/overflow.rs) · [Checked u64 corpus](../u64-checked/README.md)

The generator verifies the source bytes for each width against the pinned Rust source recipe and makes one checked graph per width.
The cases retain the original arguments and expected typed result or integer trap.
The native observer executes the original core Wasm path on Wasmtime.
It preserves signed extension in the narrow widths, high-bit unsigned `u32` values, and the full signed `i64` range.
The comparison uses the same checked interpreter definition for every width.

Run from `semantics/starstream-krs` with `KRS` set to the configured executable.

```sh
cargo build --offline --locked --jobs 2 --manifest-path integration/kink/handoffs/native-ledger-oracle/Cargo.toml
KRS_STAGE_CACHE_DIR="$TMPDIR/starstream-krs-compiled-stages" bun interpret/kink/overflow/checked-widths/generate.ts
"$KRS" kink emit --corpus interpret/kink/overflow/checked-widths
bun progress.ts run interpret interpret/kink/overflow/checked-widths compare --locked --jobs 2
```

Set `STARSTREAM_NATIVE_LEDGER_ORACLE` to replay against a separately built observer at the pinned native revision.
Wrapping arithmetic and the separate division and remainder selectors remain distinct.
