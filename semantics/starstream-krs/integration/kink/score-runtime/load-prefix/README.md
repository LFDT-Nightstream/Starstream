# First direct score getter and replay

This comparison runs the original `examples/score.star` fixture through the first two host operations in the pinned `score::load` test. It invokes `ScoreProgress::new()` and saves the resulting storage and active continuation, then directly calls `get_chips()` on the same handle. A fresh session restores the saved checkpoint and repeats the same direct getter. [Original native test](../../../../../../starstream-runtime/tests/score.rs)

Both peers independently observe the construction's zero storage, first suspension point, six registrations in order, and empty application event stream. The live and restored getters each return a typed `U64(0)` and preserve storage and suspension point. The fresh handle belongs to the second session. The native observer also checks the ordered component ABI storage record, the empty fresh context's registration list, and native table and stack cleanup. The peer compares logical storage and the active continuation.

The KRS actions resolve checked member declarations in the selected contract's reachable source modules. They validate the receiver and arguments and preserve the declared result type. Ordinary guest calls keep the advertised capability check. A separate contract and a private helper have no direct entry through these host requests.

The remainder of the native method sequence, post-retirement host calls and terminal storage restoration are tracked in the [host boundary design](../load-design.md). This corpus uses a typed runtime entry and a pinned compiler and runtime adapter.

Run from `semantics/starstream-krs`, with `KRS` set and the pinned Cargo dependencies cached.

```sh
bun integration/kink/score-runtime/build-native.ts
"$KRS" kink emit --corpus integration/kink/score-runtime/load-prefix
bun progress.ts run integration integration/kink/score-runtime/load-prefix compare --locked --jobs 1
bun progress.ts run integration integration/kink/score-runtime compare --locked --jobs 1
```
