# Effect calls after return

Both checkers retain the typed raise after the return in the original `effect_early_return.star` protected body.
The KRS checked body records the return and the unreachable suffix, and guest lowering executes the return.
A companion source with the return removed publishes the resolved `foo::hello` raise in the reachable body with the same handler identity. [Original native typed snapshot](../../../../../starstream-to-wasm/tests/snapshots/inputs@effect_early_return.star.snap)

The native and KRS checkers compare the same original source and four authored neighbors.
They reject an unreachable unknown effect, an extra argument and an out-of-range argument with their respective diagnostic families.
The mutations check both width validation and publication of the checked suffix.

The whole-body peer comparison checks the original typed suffix against the pinned compiler. [Whole checked effect bodies](../upstream/checked-facts/wasm-complete-effect-bodies/README.md)

Run from `semantics/starstream-krs` with the pinned KRS executable and `STARSTREAM_MODULE_CHECK_ORACLE` set to the [pinned native module checker](../postfix-calls/README.md).

```sh
leaf=typecheck/kink/effect-return-suffix
"$KRS" kink compare --corpus "$leaf" --locked
"$KRS" kink query --corpus "$leaf" --lock "$leaf/kink.lock" --locked
"$KRS" kink run --corpus "$leaf" --lock "$leaf/kink.lock" --locked
```
