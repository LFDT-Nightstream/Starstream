# Completion-target Score runtime

The peers verify the exact `examples/score.star` bytes at Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a` before running the [original Score runtime observations](../../../../../../starstream-runtime/tests/score.rs).
The historical Score leaves and their locks retain their original reference.

| Original selector | Compared observation |
| --- | --- |
| `example` | The zero-argument coordinator returns unit. It produces one live `ScoreProgress` output at suspension 1 with chips 42, mult 4, six ordered method registrations, and no application events. |
| `load` through `finish` | Direct construction starts at suspension 1 with zero storage and six ordered methods. Every one of the 11 direct calls is repeated from its own pre-call checkpoint in a fresh store. Typed results, active checkpoints, retirement, and application events agree. The final call emits `score/finish(U64(24))`. |
| `load` after `finish` | The original and fresh terminal getters each read chips 3 and mult 8 from the retained storage. Both fresh reads preserve storage and emit no events. |

The first-getter prefix is already included in the active comparison.
The native observer checks the physical component storage carrier and lifted fields, and the applicable Wasmtime drop flags and table and stack cleanup.
The KRS peers instead check logical checkpoints and guest state. The independent pinned Rust harness retains the original physical import, export, and cleanup assertions.

From `semantics/starstream-krs`, use a prepared archive at the completion pin and its warmed test-profile target. The builder verifies archive sources and lock provenance, links the two existing native observers, and records the binary and observer source digests.

```sh
leaf=integration/kink/score-runtime/completion-target
export STARSTREAM_COMPLETION_SCORE_ORACLES=/absolute/path/to/observer-directory
bun "$leaf/build-native.ts" /absolute/path/to/pinned/archive "$STARSTREAM_COMPLETION_SCORE_ORACLES"
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
```
