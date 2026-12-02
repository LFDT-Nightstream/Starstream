# UTXO method source AST

This corpus compares the native parser and the KRS syntax facet on twelve original Rust typechecker fixtures and three original parser fixtures.
The manifest generator reads the exact source bytes from the [checker corpus](../../../../typecheck/kink/upstream/FLOW.toml) and [parser corpus](../../upstream/FLOW.toml).
The case IDs identify the pinned selectors in [the native unit tests](../../../../../../starstream-compiler/src/typecheck/tests.rs).

The AST comparison covers all four public method forms, including empty unit bodies with and without parameters, plus methods with explicit results.
It preserves constructor and private helper members alongside public methods, with the original member order.
The [diagnostic batch](../../../../typecheck/kink/upstream/diagnostics/batched/FLOW.toml) checks the separate static rejections for public method bodies.
The two syntax rejections place `pub` inside an ABI implementation or before `main`.

The locked comparison records 15 acceptance decisions and 13 normalized ASTs.
The original parser case witnesses a public parameter and two public method forms in the same declaration.
Four mutation controls independently change the marker in each grammar production, covering methods with or without parameters and methods with or without a result.
KINK kills all four with the original checker inputs.
Execution-derived coverage records 11 of 308 obligations across the syntax definition.
The four nested method productions remain open in execution-derived coverage. The native AST comparisons and the grammar mutants exercise their parsed terms directly.

From `semantics/starstream-krs`, with the native oracle built and `KRS` set, check the fixture generation and replay the comparison.

```sh
bun syntax/kink/resource-declarations/public-methods/generate.ts --check
bun progress.ts run syntax syntax/kink/resource-declarations/public-methods compare --locked
bun progress.ts run syntax syntax/kink/resource-declarations/public-methods coverage --locked
bun progress.ts run syntax syntax/kink/resource-declarations/public-methods query --verify --locked
bun progress.ts run syntax syntax/kink/resource-declarations/public-methods run --locked
```
