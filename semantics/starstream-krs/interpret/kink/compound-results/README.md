# Exported Option and Result values

These authored sources exercise the two exported return types in `docs/semantics-review.md`. Each source exports one function whose Boolean argument selects one of its two cases. The original `option_result.star` fixture uses compound results inside helper calls and has a separate core Wasmtime comparison.

| Source and checked return | Argument | KRS guest return | Tag and fields |
| --- | --- | --- | --- |
| `option-result-export.star`, `Option<i64>` | `true` | `Some(-17)` | 1, signed i64 payload |
| `option-result-export.star`, `Option<i64>` | `false` | `None` | 0, no payload |
| `result-result-export.star`, `Result<i64, bool>` | `true` | `Ok(42)` | 0, signed i64 payload |
| `result-result-export.star`, `Result<i64, bool>` | `false` | `Err(false)` | 1, Boolean payload |

The generator checks the complete published result shape for each export.
Each query then requires that shape and the exact tagged value at the guest invocation boundary.

Pin `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a` accepts source typing for both programs.
Native compilation panics inside `ComponentAbiType::get_store_fns` while generating the export wrapper's indirect result spill.
Option reaches `component_abi.rs:301:48`, and Result reaches `component_abi.rs:302:48`.
Both report `not yet implemented`.
The observer verifies the panic and the wrapper call stack, then retains the diagnostic without the machine-specific checkout path or thread identifier.
The failure occurs before Wasm component validation, instantiation, or a call.

The native snapshot uses one case per source because this failure precedes argument evaluation.
The `option-some` and `result-ok` cases each carry an independent guest query and their own pinned native diagnostic.
The `option-none` and `result-err` cases additionally seal the alternative guest values.
The comparisons cover native code-generation failure and KRS typed guest values.
Component serialization, ABI lifting, and host receipt of a compound result remain open.

## Replay

Run from `semantics/starstream-krs`.
Set `STARSTREAM_COMPOUND_RESULT_ORACLE` to a debug build of the existing `--checked-integer` observer against the pinned Starstream compiler.
The verified local executable is `integration/kink/handoffs/native-ledger-oracle/target/debug/starstream-pinned-checked-u64-oracle`.
This observer checks source types and invokes native code generation before it interprets its integer runtime request.
The adapter requires the code-generation panic before using the diagnostic as a snapshot.

```sh
export STARSTREAM_KRS_DIR="$PWD"
export KRS=/path/to/k-rust/target/debug/krs
export CARGO_NET_OFFLINE=true CARGO_BUILD_JOBS=2
peer="${STARSTREAM_COMPOUND_RESULT_CORPUS:-$PWD/interpret/kink/compound-results}"

bun "$peer/generate.ts"
"$KRS" kink emit --corpus "$peer"
"$KRS" kink compare --corpus "$peer" --lock "$peer/kink.lock" --locked --jobs 2
"$KRS" kink query --corpus "$peer" --lock "$peer/kink.lock" --locked
```

To regenerate the pinned diagnostics, use `krs kink accept --corpus "$peer" --projection native-compound-result-codegen` to regenerate both diagnostic snapshots.

The locked replay matched both native diagnostic snapshots and hit all four KRS patterns.
The `checked-guest-result` projection observes the typed return at the guest boundary. Two mutations that erase or retag the variant were killed by the first candidate, `generated/option-some.toml`.
All four baseline expectations also passed locked. The projection includes `reason` so KINK can decide the interpreter's declared end class. [Inconclusive baseline reproducer](../../../docs/kink-baseline-expectation-exit.md)
