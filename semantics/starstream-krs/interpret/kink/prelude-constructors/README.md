# Closed Option and Result constructors

These four authored wrappers construct local `Option` or `Result` values and return a signed 64-bit value through a tail match.
The generated cases share a single checked graph.
Generation checks the closed enum layout on the let binding, constructor, and match subject, as well as the constructor's case index and payload and the fields bound by each arm. [Source](prelude.star) · [Checked shape assertions](fixture.ts)

| Wrapper | Checked constructor | Returned value |
| --- | --- | ---: |
| `result_ok` | `Ok` at index 0 with `i64(42)` | 42 |
| `result_err` | `Err` at index 1 with `bool(false)` | -23 |
| `option_some` | `Some` at index 1 with inferred `i64(31)` | 31 |
| `option_none` | `None` at index 0 with no payload, annotated `Option<i64>` | -11 |

KINK compares the checked interpreter's completed outcome and typed return value against the native Starstream compiler and core Wasmtime using the same authored source.
These runtime wrappers have their own provenance. The private compiler selectors are covered separately in the [checker corpus](../../../typecheck/kink/upstream/diagnostics/prelude-constructors/FLOW.toml).

Run from `semantics/starstream-krs` with `KRS` and `STARSTREAM_NATIVE_LEDGER_ORACLE` set.
The [checked integer corpus](../overflow/checked-widths/README.md) documents the shared pinned native observer.

```sh
bun interpret/kink/prelude-constructors/generate.ts
bun progress.ts run interpret interpret/kink/prelude-constructors compare --locked --jobs 2
```
