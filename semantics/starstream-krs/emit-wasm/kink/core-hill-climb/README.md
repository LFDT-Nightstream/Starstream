# Typed Core lowering rules

This corpus exercises the `starstream-emit-wasm:core` configuration directly.
The generated cases carry checked module graphs from five original sources at `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a` and one authored parameter offset control.
The generator verifies the exact source bytes before invoking the normal parser and checker.

The two add cases share a checked graph and select checked or wrapping arithmetic.
The value and Unit conditional cases preserve the original nested branches.
The neighboring loop source checks successfully and reaches the emitter's `unsupported-core-body` refusal at the loop.

The patterns judge the resulting Core Wasm artifact.
They require the checked call and wrapping instruction, both nested conditional signatures, all three Unit-arm drops, the exact radix local layout and initializer stores, the nonzero parameter offset, and the explicit refusal.
The mutations bypass the checked-add helper, omit the discard instruction, and ignore the parameter offset when storing a local.
The [add](../typed-core/README.md), [conditional](../typed-conditionals/README.md), and [local](../typed-locals/README.md) execution corpora exercise the artifacts in the separate guest engines.

The query and mutation results are locked.
Tier 1 is a report under the pinned KINK build. The seven cases cover 176 of 1,211 obligations across the composed definition.

Run from `semantics/starstream-krs` with the configured KRS.

```sh
leaf=emit-wasm/kink/core-hill-climb
bun "$leaf/generate.ts"
"$KRS" kink emit --package starstream-emit-wasm --definition core --corpus "$leaf"
"$KRS" kink query --package starstream-emit-wasm --definition core --corpus "$leaf" --locked
"$KRS" kink run --package starstream-emit-wasm --definition core --corpus "$leaf" --jobs 2 --compile-workers 1 --locked
"$KRS" kink coverage --package starstream-emit-wasm --definition core --corpus "$leaf" --tier 1
```
