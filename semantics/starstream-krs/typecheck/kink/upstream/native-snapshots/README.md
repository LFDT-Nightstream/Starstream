# Native single-file checker snapshots

This corpus preserves the original native phase and rendering for all 169 single-file checker sources.
The parent `FLOW.toml` remains the exact source registry and runs independent checker acceptance comparisons.
The `checker-snapshot` fixture-input facet supplies the raw source and accepts the native `phase` and `rendered` cells.
Its implementation invokes the existing `--typecheck-snapshot` oracle, and KINK compares the complete native answer to the archived snapshot.

The independent acceptance projection covers 163 exact sources.
Six WIT namespace inputs use the [checked-graph catalog peer](../../name-resolution/wit-packages/upstream/README.md), with the Cardano and Ledger catalog alongside their original source bytes.
The acceptance projection lists these six exclusions explicitly. The source registry and native snapshot corpus keep all six programs.
The scoped checker corpora record normalized diagnostics and checked-artifact observations.

From `semantics/starstream-krs` with `KRS` and the existing native oracle configured:

```sh
bun typecheck/kink/upstream/generate-snapshots.ts
"$KRS" kink emit --corpus typecheck/kink/upstream/native-snapshots
"$KRS" kink compare --corpus typecheck/kink/upstream/native-snapshots --locked --jobs 2
"$KRS" kink compare --corpus typecheck/kink/upstream --jobs 2
```

Set `STARSTREAM_NATIVE_ORACLE` to select the native oracle for both corpora. It provides `--typecheck-snapshot` and `--check-acceptance`.
