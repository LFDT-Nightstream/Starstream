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

The `script-abi` facet checks flat export parameter budgets on the selected checked graph.
Its canonical corpus ([kink/script-abi/FLOW.toml](kink/script-abi/FLOW.toml) · [patterns](kink/script-abi/PATTERNS.toml) · [mutations](kink/script-abi/MUTATIONS.toml) · [lock](kink/script-abi/kink.lock)) runs the wide-helper workspace and boundary controls.
