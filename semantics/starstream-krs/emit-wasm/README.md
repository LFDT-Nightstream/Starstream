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
The serializer covers this lowering slice. The [typed unparse request](../docs/krs-typed-artifact-unparse.md) describes the grammar operation needed to share printing with wasm-krs.
The lowering slice supports a single exported script with i64 parameters and an i64 or Unit result.
i64 expressions support parameter and local reads, literals, and addition.
Local declarations and reads support i64, u8, and u16. Wasm uses i32 carriers for the two narrow unsigned types.
Locals follow parameters in checked slot order, and each declaration evaluates its initializer before storing the result.
Bodies also support tail expressions, returns, scalar discards, and terminal conditionals with Boolean literal conditions.
Checked addition traps on signed overflow. `--wrap-overflows` selects wrapping
addition. Other definitions, linked dependencies, and unsupported bodies or
expressions return a refusal. The export name currently uses the lowercase
ASCII identifier subset that needs no component name normalization.

The `emit` facet retains the earlier text and component path and its corpus.
The current KRS compiler refuses that facet at its existing quoted external-ID
string. The typed Core facet has its own runnable KINK comparison.
Typed component packaging, linkage, ABI naming, and broader guest lowering
are separate milestones. The [Core execution corpus](kink/typed-core/README.md)
compares actual return values and traps against the pinned native compiler.

[Conditional execution cases](kink/typed-conditionals/README.md) exercise typed result and Unit branches.
[Local execution cases](kink/typed-locals/README.md) exercise the original radix fixture and a parameter offset control.
The [direct lowering corpus](kink/core-hill-climb/README.md) checks emitted instructions, scoped refusal, and mutations against the emitter configuration.

The `script-abi` facet checks flat export parameter budgets on the selected checked graph.
Its [comparison corpus](kink/script-abi/README.md) runs the original wide-helper workspace and two boundary controls against the pinned compiler.
