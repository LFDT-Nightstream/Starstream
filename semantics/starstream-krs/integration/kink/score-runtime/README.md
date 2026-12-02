# Score runtime output

This corpus runs the original `example` coordination export from [`examples/score.star`](../../../../../examples/score.star) against the current checked-graph guest and the pinned Starstream runtime. The native adapter uses the host from the [original Rust suite](../../../../../starstream-runtime/tests/score.rs) and the native pin from the [migration manifest](../../../docs/kink-upstream-migration.toml). Both sides require the exact pinned source bytes.

The required peer check compares a unit return, one live output at the first suspension, the `chips` and `mult` storage fields, the six registered method hashes in order, and the application event count. Native also verifies the ordered typed storage record and its `yield1 = 1` and `yield1-v1 = 2` fields, then releases the output. The KRS artifact represents its continuation as a logical suspension point. Shared runtime harness assertions for component import and export metadata and native resource-table cleanup remain separate from the peer projection.

## Adjacent assertions

The native runtime `load` test calls a constructed UTXO directly from the embedding. It repeats each of 13 calls against pre-call storage loaded into a fresh store, checks typed method results after retirement, and verifies events and cleanup. The [active method comparison](load-active/README.md) covers the constructor and all 11 calls through `finish`, with independent live and fresh results. The [terminal getter comparison](load-terminal/README.md) covers the final two calls on retained terminal storage. The [first direct getter comparison](load-prefix/README.md) retains its own lock. Wasmtime's physical storage encoding, host drop flags, and resource-table cleanup are native observations. The ignored legacy score comparison files use an earlier source-consuming integration definition. [Direct host boundary design](load-design.md)

The [ledger proving harness](../../../../../starstream-ledger/tests/proving.rs) exercises a separate boundary on the same source. A scoped KRS ledger probe assembled the example's guest output as one new output with no inputs. The existing hydrated-UTXO trace projection stops at the fresh constructor `Create` event. The token projection accepts the constructor and stops at the first ordinary UTXO method `Call`. The transaction assertion about two native execution traces, the `update` and `end` scenarios, and proof assertions remain open.

## Reproduce

From `semantics/starstream-krs`, with the pinned Cargo dependencies cached and `krs` on the path or set through `KRS`:

```sh
bun integration/kink/score-runtime/build-native.ts
bun progress.ts run integration integration/kink/score-runtime compare --locked --jobs 1
```
