# Starstream Wasm lowering

The `core` facet consumes a checked module graph, an explicit contract entry,
and an overflow mode. It publishes a `wasm-krs` Core Wasm module term.
Composition uses `wasm-krs:core-syntax` under the `wasm_mode=core_syntax`
configuration setting. The emitter owns the lowering state.

From `semantics/starstream-krs`, lower the original add example to typed JSON.

```sh
bun typecheck/run.ts --entry ../../starstream-to-wasm/tests/inputs/add.star \
  | bun emit-wasm/core.ts --entry add.star
```

Pass `--wat` on the last command to serialize the typed term as WAT.
The serializer covers this lowering slice.
The lowering slice supports a single exported script with i64 parameters and an i64 or Unit result.
i64 expressions support parameter and local reads, literals, and addition.
Local declarations and reads support i64, u8, and u16. Wasm uses i32 carriers for the two narrow unsigned types.
Locals follow parameters in checked slot order, and each declaration evaluates its initializer before storing the result.
Bodies also support tail expressions, returns, scalar discards, and terminal conditionals with Boolean literal conditions.
Checked addition traps on signed overflow. `--wrap-overflows` selects wrapping
addition. Other definitions, linked dependencies, and unsupported bodies or
expressions return a refusal. The export name currently uses the lowercase
ASCII identifier subset that needs no component name normalization.

The `emit` facet retains the earlier text and component path.
The typed Core facet has its own canonical KINK corpus ([kink/core/FLOW.toml](kink/core/FLOW.toml) · [patterns](kink/core/PATTERNS.toml) · [mutations](kink/core/MUTATIONS.toml) · [lock](kink/core/kink.lock)) covering typed values, conditionals, locals, overflow modes, scoped refusal, and mutations.
Typed component packaging, linkage, ABI naming, and broader guest lowering are separate Phase 4 milestones.

## Scalar execution checks

From `semantics/starstream-krs`, with `KRS` pointing at the pinned executable and
`wasm-tools` or `wat2wasm` on PATH, run the following commands.

```sh
cargo build -p starstream-krs --features native-oracle --bin starstream-native-oracle
bun emit-wasm/kink/core/compare-execution.ts
```

Append case names such as `add-checked add-wrapping` for a focused run.
The full run checks all successful Core cases and fails if a case lacks vectors.
Each invocation has an explicit expected i64 result, Unit result, or trap.
Each case loads the Starstream source, runs the KRS checker and compares its output with the checked graph saved in the KINK corpus.
The interpreter and Core emitter both consume the freshly checked graph.
The typed module goes directly to `wasm-krs` and separately through WAT to Bun's WebAssembly engine.
The native oracle compiles the same Starstream source independently and runs it in Wasmtime.

For example, all four paths must return 42 for `add(-23, 65)`.
Adding one to the maximum signed i64 must trap with overflow checks enabled and return the minimum signed i64 with checks disabled.
The native oracle reports `wasm-unreachable`. These fixtures isolate arithmetic as the cause of that trap.
The wrapping-add control substitutes `i64.and` for `i64.add` and checks that a
successful call returning the wrong value fails comparison.

This executable check runs separately from KINK's emission patterns and lock.
The refused loop case remains covered by the emission corpus.

## Script ABI

The `script-abi` facet checks flat export parameter budgets on the selected checked graph.
Its canonical corpus ([kink/script-abi/FLOW.toml](kink/script-abi/FLOW.toml) · [patterns](kink/script-abi/PATTERNS.toml) · [mutations](kink/script-abi/MUTATIONS.toml) · [lock](kink/script-abi/kink.lock)) runs the wide-helper workspace and boundary controls.
