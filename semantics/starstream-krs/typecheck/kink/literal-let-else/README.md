# Literal let-else coverage

Two original guest fixtures exercise a literal binding that succeeds or reaches its fallback, including a narrow integer subject.
The static controls independently compare native E0058 for a fallback that completes normally and E0044 for a pattern literal outside the subject's width.
The locked patterns check successful publication and verify that the checker publishes no artifact for either invalid control.

The original literal-branch fixture kills the mutation that swaps the two continuations.
The negative controls kill the mutations that allow fallback fallthrough and skip pattern range validation.
The diagnostic-only view gives the same answer for the branch swap because the swap changes the published artifact without changing either diagnostic.
The [guest corpus](../../../interpret/kink/let-patterns/README.md) independently compares the two original runtime branches.

Tier 1 covered 394 obligations with these four programs and admitted the checker with no critical-pair findings.
The remaining coverage obligations include rules for unrelated checker features.

Run from `semantics/starstream-krs` with `KRS` and the native oracle available.

```sh
bun progress.ts run typecheck typecheck/kink/literal-let-else coverage --tier 1
bun progress.ts run typecheck typecheck/kink/literal-let-else query --verify --locked
bun progress.ts run typecheck typecheck/kink/literal-let-else compare --locked --jobs 1
bun progress.ts run typecheck typecheck/kink/literal-let-else run --locked --jobs 1
```
