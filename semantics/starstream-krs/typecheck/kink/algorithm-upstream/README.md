# Upstream checker algorithms

This flow translates two pinned Rust builtin registry tests and four pinned exhaustiveness
tests into source programs. The acceptance projection is a first pass. The migration inventory
tracks the underlying signature, package resolution, and match coverage assertions.

- The Cardano source with two zero-argument `runtime blockHeight()` calls typechecks on both
  sides. The signature query verifies the WIT target, zero parameters, and the `i64` result.
  The argument and missing-`runtime` controls match native E0030 and E0039. [WIT package lock](../name-resolution/wit-packages/kink.lock)
- The [unique-final Option comparison](../option-search/kink.lock) accepts the complete and
  wildcard matches, rejects the missing variant (E0027), and reports the redundant arm (E0028).
  The ordinary runner needs a multi-state fix for the same sources.
- The [package namespace replay](../name-resolution/wit-packages/kink.lock) accepts
  `starstream:std` and matches native E0035 for a nonexistent package. Its controls separate
  registered package identity from the embedding's host signatures.

Run the nine inputs as one KINK batch from `semantics/starstream-krs` with `KRS` set
and the native compiler observer built.

```sh
bun progress.ts run typecheck typecheck/kink/algorithm-upstream compare --jobs 2
```
