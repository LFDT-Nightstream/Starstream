# ABI narrowing site boundaries

These authored controls extend the [existing lexical usage cases](../usage-policy/README.md).
Both checkers read the same sources. The native checker is pinned to `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`. The checker projection compares admission and the refusal category mapped from E0049.

| Control | Checked observation |
| --- | --- |
| `aliased-transition` | Admits two calls through locals initialized from the same narrowed argument. A checked graph query verifies both initializers and both call receivers. |
| `direct-transition` | E0049 when the two call receivers are changed to the narrowed variable. |
| `same-alias-twice` | Admits two calls through the same inferred alias. |
| `branch-then-direct` | E0049 when the first direct call appears inside a conditional branch. |
| `direct-then-loop` | E0049 when the second direct call appears in a constant-false loop. |
| `fresh-after-branch` | Admits the two direct calls when the second uses a separate ABI probe. |
| `unreachable-after-return` | E0049 for a second direct call after an unconditional return. |

The `advance` declaration returns unit, so its implementation could resume the UTXO and change its available ABIs. The observations stop at static checking. The policy for tracking proof validity through aliases, merging paths and reusing a narrowing across iterations remains open. [E0049 guide](../../../../../../../../docs/errors/E0049.md), [UTXO lifetimes](../../../../../../../../docs/language-spec.md#utxo-methods-and-coroutine-lifetimes)

Run from `semantics/starstream-krs` with the configured `KRS`.

```sh
leaf=typecheck/kink/upstream/diagnostics/abi-values/site-boundaries
bun typecheck/kink/upstream/checked-facts/build-native.ts \
  typecheck/kink/name-resolution/native-check.rs "$leaf/.native-check"
bun "$leaf/generate.ts"
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 1 --locked
"$KRS" kink query --corpus "$leaf" --locked
```
