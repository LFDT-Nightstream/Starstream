# Checked `u64` arithmetic

This corpus covers the nine `u64` variants of `test_overflow_traps_for_every_width` at Starstream revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`. [Original test](../../../../../../starstream-to-wasm/tests/overflow.rs)

All nine cases use the same checked graph.
The generator verifies that its source matches the pinned Rust test's `compile_arithmetic("u64")` recipe byte for byte.
Each case gives the original export name and arguments to the KRS guest.
The native observer uses the original core Wasm compile and Wasmtime invocation path, where an unsigned argument is carried as its underlying `i64` bits.
The peer decodes successful results as unsigned values and maps native checked-arithmetic traps to the guest's `integer-trap` outcome.
The adapters preserve `18446744073709551615` exactly across the argument and result boundaries.

The variants cover addition overflow and the largest valid sum, multiplication overflow and valid products at the upper bound, division by one, and subtraction's zero and underflow boundaries.
The other widths, wrapping arithmetic, and the separate division and remainder selectors remain separate from this cohort.

Run from `semantics/starstream-krs` with `KRS` set to the configured executable.

```sh
cargo build --offline --locked --jobs 2 --manifest-path integration/kink/handoffs/native-ledger-oracle/Cargo.toml
bun interpret/kink/overflow/u64-checked/generate.ts
"$KRS" kink emit --corpus interpret/kink/overflow/u64-checked
bun progress.ts run interpret interpret/kink/overflow/u64-checked compare --locked --jobs 2
```

Set `STARSTREAM_NATIVE_LEDGER_ORACLE` to replay against a separately built observer at the pinned native revision.
