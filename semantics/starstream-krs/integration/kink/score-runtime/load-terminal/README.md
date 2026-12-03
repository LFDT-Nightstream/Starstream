# Score terminal getter replay

This corpus covers the last two direct calls in the pinned [`score::load` test](../../../../../../starstream-runtime/tests/score.rs#L622) against [the exact score source](../../../../../../examples/score.star). Both peers run the original sequence through `finish()` and call `get_chips()` and `get_mult()` on the same retained handle. Each fresh replay restores that backend's actual terminal storage saved before the corresponding call.

The projection compares terminal storage, the two typed live and fresh results, their unchanged fields, the whole live event stream and the absence of events during either fresh getter. Both observers verify the `score` event namespace. The KRS host checkpoint carries the declared resource and typed storage. The guest observes retirement separately. The live sequence and both restored getter runs must produce no new guest outputs and finish with empty pending invocations, continuations, and effect scopes. The active method transitions retain [their existing comparison and lock](../load-active/README.md).

The pinned native observer verifies the physical terminal storage layout and releases both original and fresh retained handles. The original context stays dropped after `finish()`. Each fresh context remains undropped, and the adapter deletes that context entry explicitly. Table, instance stack and effect stack cleanup are native assertions.

Derived KRS-only controls exercise the source-call boundary. A terminal argument fails export argument validation. Calling a method through source after `finish()` traps. A resource retired solely through source never gains direct host ownership. These controls are checked independently of the paired projection.

The typed coverage cases start from the pinned checked graph and an observed terminal checkpoint. Four KINK patterns cover a successful fresh read, invalid storage, a foreign declaration, and duplicate handles. Three focused mutants change terminal getter admission, recorded storage, or restore type validation. The first two fell to the first fresh-getter case, and the last fell to a second candidate with malformed storage.

## Reproduce

Run from `semantics/starstream-krs` with the pinned Cargo dependencies cached and `KRS` set.

```sh
bun integration/kink/score-runtime/load-terminal/build-native.ts
"$KRS" kink emit --corpus integration/kink/score-runtime/load-terminal
bun progress.ts run integration integration/kink/score-runtime/load-terminal compare --locked --jobs 1
bun integration/kink/score-runtime/load-terminal/generate-coverage.ts
bun progress.ts run integration integration/kink/score-runtime/load-terminal/coverage coverage --tier 1
bun progress.ts run integration integration/kink/score-runtime/load-terminal/coverage query --locked
bun progress.ts run integration integration/kink/score-runtime/load-terminal/coverage run --locked --jobs 2 --compile-workers 2
```
