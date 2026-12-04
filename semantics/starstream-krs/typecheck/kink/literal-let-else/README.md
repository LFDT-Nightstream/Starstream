# Literal let-else coverage

Two original guest fixtures exercise a literal binding that succeeds or reaches its fallback, including a narrow integer subject.
The checker accepts terminal literal bindings with and without annotations when their fallback returns.
Empty fallbacks in literal and named variant bindings parse and are rejected by the checker with E0058.
The initializer is checked before the fallback, and the fallback is checked for divergence before checking compatibility of the scalar pattern.
The locked patterns verify checked artifact publication on acceptance and refusal for E0058 and E0044.

The original literal-branch fixture kills the mutation that swaps the two continuations.
The negative controls kill the mutations that allow fallback fallthrough, skip pattern range validation, and check scalar pattern compatibility before the fallback.
The mutation projection observes the rejection reason and the published checked body.
The branch swap changes the checked body. The fallback-order mutation changes the reason on an input that both versions reject.
The separate native acceptance comparison still uses the pinned compiler.
The [guest corpus](../../../interpret/kink/let-patterns/README.md) independently compares the two original runtime branches.

At the earlier checker checkpoint, Tier 1 covered 537 of 4,036 obligations with these 11 programs.
The remaining coverage obligations include rules for unrelated checker features.

Run from `semantics/starstream-krs` with `KRS` and the pinned native module-checker oracle available.
Set `STARSTREAM_MODULE_CHECK_ORACLE` to the executable built using [the pinned module checker recipe](../postfix-calls/README.md).

```sh
bun progress.ts run typecheck typecheck/kink/literal-let-else coverage --tier 1
bun progress.ts run typecheck typecheck/kink/literal-let-else query --verify --locked
bun progress.ts run typecheck typecheck/kink/literal-let-else compare --locked --jobs 1
bun progress.ts run typecheck typecheck/kink/literal-let-else run --locked --jobs 1
```
