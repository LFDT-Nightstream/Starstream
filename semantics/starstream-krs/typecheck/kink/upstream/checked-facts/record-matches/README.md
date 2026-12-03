# Upstream checked records and scalar matches

These seven cases preserve the exact source from the original native checker tests.
Both adapters read checked program artifacts.
The comparison includes record declarations with ordered field names and types, initializer values in their declared fields, and field accesses with their resolved names and indices.
For record-valued branches it includes the resulting structural shape and each branch's typed body.
For scalar matches it includes the subject, literal discriminants and their resolved types, ordered arm bodies, and the final fallback body.
The final Boolean arm is the fallback only when its literal is the sole possibility left by the preceding arm.
[Original cases](../../FLOW.toml) · [KINK flow](FLOW.toml)

From `semantics/starstream-krs`, build the native observer from the pinned compiler, prepare the checked artifacts, and replay the saved comparison.

```sh
bun typecheck/kink/upstream/checked-facts/build-native.ts
bun typecheck/kink/upstream/checked-facts/record-matches/prepare.ts
bun progress.ts run typecheck typecheck/kink/upstream/checked-facts/record-matches compare --locked
```

Preparation runs the current checker on the exact fixture bytes and saves each checked program with its source digest, emitted definition digest, and k-rust facade revision.
The KRS observer reads that prepared artifact and verifies its source digest.
The native observer independently checks the original source during each comparison.
Regenerate the artifacts after changing the fixtures, checker definition, or checker tooling and before an integration checkpoint that relies on this evidence.
If the regenerated receipt identity changes, review the scoped comparison before refreshing its lock.
