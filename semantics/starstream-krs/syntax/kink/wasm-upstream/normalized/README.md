# Normalized ASTs for the original Wasm source fixtures

The manifest reuses the 40 original single-file sources in the [parser acceptance corpus](../acceptance/FLOW.toml). It compares the full normalized AST cell to the pinned native parser and leaves the native debug snapshots in their existing corpus. All 40 required comparisons agree, including sources whose later compiler stages report errors. Multifile fixtures use the separate [workspace loader](../../wasm-workspace-upstream/direct/FLOW.toml).

Run from `semantics/starstream-krs` with `KRS` configured and `STARSTREAM_NATIVE_AST_ORACLE` selecting the pinned native AST observer in `syntax/kink/native-ast.rs`.

```sh
leaf=syntax/kink/wasm-upstream/normalized
bun "$leaf/generate.ts"
"$KRS" kink emit --corpus "$leaf"
bun progress.ts run syntax "$leaf" compare --locked --jobs 2
```
