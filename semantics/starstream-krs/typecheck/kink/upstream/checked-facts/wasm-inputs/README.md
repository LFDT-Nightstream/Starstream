# Checked facts from original Wasm snapshot sources

Both subjects check the same fourteen files from `starstream-to-wasm/tests/inputs` at Starstream `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`. Their bytes are also unchanged from the migration baseline. The KRS subject loads each original source with the syntax package, passes the source graph into the checker, and reads the checked module. This covers the shebang in `empty.star` through the ordinary parser path.

The comparison covers declarations and applicable checked body facts, including lexical bindings, resolved integer widths, record field indices, storage reads and writes, and conditional and loop structure. The original `if_expression.star` exposes a parsed `else if` chain. The native observer represents its checked branch list as a nested conditional, preserving condition order and result types on each branch. In `multiple_functions.star` both branches explicitly return unit, and the separate `compute` helper has an inferred `i64` local and result. The integer projection compares inferred types for ordinary literals and compares exact integers in selected aggregate and pattern facts.

`utxo_impl_abi.star` and `yield.star` also compare resolved ABI identities, method order and bodies, the checked yield ABI, and terminal resume.

From `semantics/starstream-krs`, with `KRS` set to the pinned executable:

```sh
bun typecheck/kink/upstream/checked-facts/build-native.ts
leaf=typecheck/kink/upstream/checked-facts/wasm-inputs
"$KRS" kink emit --corpus "$leaf"
bun progress.ts run typecheck "$leaf" compare --locked --jobs 2
```

The original Rust inference logs and emitted Wasm snapshots remain separate evidence. [Wrapper assertion inventory](../../../../../docs/wasm-snapshot-assertion-audit.md)
