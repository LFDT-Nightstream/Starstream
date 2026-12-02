# Checked division and remainder

This corpus covers all 52 calls in `test_signed_division_is_floored_for_every_width` and all eight calls in `test_unsigned_division_truncates` at Starstream revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`. [Original tests](../../../../../../starstream-to-wasm/tests/overflow.rs)

The signed cases compare quotient and remainder for all four sign pairs, exact division, and division near the minimum value.
They also compare the zero remainder of `MIN % -1` for every signed width.
The unsigned cases compare the quotient and remainder of `MAX / 16` for each width, including the exact `u64` quotient beyond JavaScript's safe integer range.
The original selectors assert successful typed returns.
Zero-divisor traps and signed division overflow belong to separate upstream assertions.

Every case enables overflow checking.
The native observer uses the original core Wasm and Wasmtime path with checked native compilation.
The generator validates each source against the pinned recipe and reuses the matching checked graph when available.

Run from `semantics/starstream-krs` with `KRS` set to the configured executable.

```sh
cargo build --offline --locked --jobs 2 --manifest-path integration/kink/handoffs/native-ledger-oracle/Cargo.toml
bun interpret/kink/overflow/checked-division/generate.ts
"$KRS" kink emit --corpus interpret/kink/overflow/checked-division
bun progress.ts run interpret interpret/kink/overflow/checked-division compare --locked --jobs 2
```

Set `STARSTREAM_NATIVE_LEDGER_ORACLE` to replay against a separately built observer at the pinned native revision.
