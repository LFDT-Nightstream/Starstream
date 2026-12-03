# Function return paths

The six cases preserve the original checker inputs.
A final `while` leaves a possible path to the end of the function without a value.
A final conditional statement satisfies the return requirement when both branches return.
The explicit-unit control still reports a type mismatch for a unit expression in an integer result position.

All six exact native Rust tests passed at the pinned compiler revision, and all seven diagnostic-family comparisons passed locked replay.
The native peer compares one family per program when the compiler emits several diagnostics of the same family.
Their multiplicities and source locations remain covered by the pinned native snapshots and await an independent KRS projection.

Run from `semantics/starstream-krs` with the native oracle built and `KRS` set.

```sh
bun typecheck/kink/upstream/diagnostics/return-paths/generate.ts --check
"$KRS" kink emit --package starstream-typecheck --definition main --corpus typecheck/kink/upstream/diagnostics/return-paths
bun progress.ts run typecheck typecheck/kink/upstream/diagnostics/return-paths compare --locked --jobs 1
```
