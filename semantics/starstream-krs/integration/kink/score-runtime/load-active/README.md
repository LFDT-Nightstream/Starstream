# Active score methods and fresh-store replay

This corpus uses the exact [pinned score source](../../../../../../examples/score.star) and the [original runtime load sequence](../../../../../../starstream-runtime/tests/score.rs#L458). Its action list starts after construction and follows the eleven calls from the first `get_chips()` through `finish()`.

Each observer keeps one uninterrupted resource session for the live calls. Before each call it saves that session's actual pre-call storage and active suspension. It then repeats the call in an independent session hydrated from that checkpoint. The native observer uses the original Wasmtime storage get and set operations. KRS checks the source once, batches the live constructor and calls, reads each typed completion, and uses its own active checkpoint to start each replay.

The peer compares construction storage and ordered method registrations. For every method it compares the arguments, typed live and fresh results, and resulting active storage and suspension point. The last call returns unit and retires the resource on both backends. Both observers verify the `score` event namespace and compare event names and checked parameter types for the whole live stream and each fresh call. The last replay emits `score/finish(U64(24))`. Fresh and live KRS sessions must have no new guest outputs, only the retained resource in each result, and empty pending invocations, continuations, and effect scopes. The native observer separately checks equality of raw live and reloaded component storage, no new Wasmtime outputs, and native session cleanup.

The retired KRS view preserves resource identity. Terminal storage, post-finish getter calls, and native resource-table and stack cleanup remain outside the peer comparison. The [first-getter receipt](../load-prefix/README.md) has its own lock.

Run from `semantics/starstream-krs` with the pinned Cargo dependencies cached and `KRS` set.

```sh
bun integration/kink/score-runtime/build-native.ts
"$KRS" kink emit --corpus integration/kink/score-runtime/load-active
bun progress.ts run integration integration/kink/score-runtime/load-active compare --locked --jobs 1
```
