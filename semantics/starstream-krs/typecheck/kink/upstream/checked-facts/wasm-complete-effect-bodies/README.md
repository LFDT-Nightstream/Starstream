# Whole checked bodies of the original effect fixtures

Both peers enumerate each entire checked source module from Starstream revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
The source bytes and complete body counts are verified independently for each peer.

| Original fixture | Named routines | Embedded tests | Handler clauses |
| --- | ---: | ---: | ---: |
| `effect_early_return.star` | 0 | 1 | 1 |
| `effect_outer_handler.star` | 3 | 1 | 1 |
| `effect_raise.star` | 1 | 1 | 1 |
| `effect_raise_params.star` | 2 | 2 | 2 |
| `effect_recursion.star` | 0 | 1 | 2 |
| Total | 6 | 6 | 7 |

The projection retains local ABI effect signatures, resolved raises with checked operands and result types, and the ordered subject, handlers, and continuation of each protected block.
The containing routine, method, or embedded test and the nesting of its checked body identify each handler's owner.
The comparison includes local declaration and receiver identities, explicit return terms when present, typed handler binders, handler result types and bodies, empty capture frames, and ordinary events and calls.
Every native handler body in these five inputs projects with just its own formal bindings and local definitions in its lexical frame.
KRS independently requires no declared captures. A nonempty capture list or an enclosing lexical read requires a broader comparison.
Native effect names use a single ASCII word in these fixtures, for which the common ABI key uses lowercase spelling.

The protected subject contains `return;` followed by `raise Hello();` at source byte range `[81,95)`.
Both peers retain the return and the checked suffix with the resolved effect identity and its Unit type.
Guest lowering executes the terminal statement and leaves the suffix in the checked artifact. [Static suffix corpus](../../../effect-return-suffix/README.md)
Inference logs, native lowering, and guest execution have separate evidence. [Original selector](../../../../../../../starstream-to-wasm/tests/snapshots.rs#L121) · [KINK lock](kink.lock)

Run from `semantics/starstream-krs` with the pinned KRS executable configured.

```sh
leaf=typecheck/kink/upstream/checked-facts/wasm-complete-effect-bodies
bun typecheck/kink/upstream/checked-facts/build-native.ts typecheck/kink/upstream/checked-facts/native.rs "$leaf/.native-oracle"
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 1 --locked
```
