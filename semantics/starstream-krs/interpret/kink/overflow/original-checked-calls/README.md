# Original checked overflow calls

This corpus covers 97 calls from 66 Rust selectors at Starstream revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`. They exercise the standalone i64 arithmetic fixtures, the four signed literal minima, and the discarded-expression arithmetic fixture. The width-matrix selectors have dedicated corpora alongside this one. [Original overflow tests](../../../../../../starstream-to-wasm/tests/overflow.rs)

The generator reads the pinned source and assertions, validates the original arguments against the mapped compatibility cases, and elaborates the 63 independent source files together. The native peer compiles those pinned source bytes with overflow checks enabled and calls each original core Wasm export in Wasmtime. For five calls the compatibility invocation used `check_add` as an alias for the original export `test`. The canonical cases call `test`, and the local inventory records the alias.

The original tests assert 42 traps, 52 exact integer results, and three successful calls without a specific result. Each KINK peer comparison observes the typed result or trap and preserves exact integer values across JSON. Native division by zero and overflow traps are observed as the guest's `integer-trap`.

Run from `semantics/starstream-krs` with `KRS` set to the configured executable.

```sh
cargo build --offline --locked --jobs 2 --manifest-path integration/kink/handoffs/native-ledger-oracle/Cargo.toml
bun interpret/kink/overflow/original-checked-calls/generate.ts
"$KRS" kink emit --corpus interpret/kink/overflow/original-checked-calls
bun progress.ts run interpret interpret/kink/overflow/original-checked-calls compare --locked --jobs 2
```

Set `STARSTREAM_NATIVE_LEDGER_ORACLE` to an observer built against the pinned native revision. The generator's `--reuse-parse` option reuses local parse artifacts from the same parser checkpoint.
