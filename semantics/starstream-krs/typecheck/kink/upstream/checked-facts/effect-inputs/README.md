# Checked effect bodies in the original Wasm fixtures

This corpus checks the exact original `effect_raise`, `effect_raise_params`, `effect_outer_handler`, `effect_early_return`, and `effect_recursion` source bytes at Starstream revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
Each peer validates the input bytes against that revision before observing its actual source-checker artifact.
The native visitor resolves raise and handler targets by the checker-assigned declaration identity.
The KRS visitor follows the ABI-qualified effect keys published by the graph checker.

The common projection records the declared effect signatures, the lexical owners of the checked bodies, ordered raise sites with actual argument and result types, and checked try subjects and handler clauses.
Handler facts include the clause's binder names and types, its expected result, and the actual tail result type.
Raises nested in expression arguments contribute facts in operand order.
The `effect_outer_handler` facts place the raise inside `TriggerUtxo`'s implementation of `Trigger::trigger` and the clause inside the coordinator.
The `effect_recursion` facts distinguish the raise in the inner protected subject from the raise in the inner handler.
The `effect_early_return` subject contributes its explicit unit return. The projection ends a block at that return, so the later raise retained in the native checked tree is outside the comparison.

Ordinary call and statement operands are traversed for raises.
Ordinary call targets, dynamic handler selection, guest events, native inference traces, and emitted Wasm artifacts have separate evidence.

Run from `semantics/starstream-krs` with `KRS` configured.
The shared native builder compiles only the pinned compiler and the checked artifact observer.
Set `STARSTREAM_CHECKED_EFFECT_ORACLE` to replay with an already-built pinned observer.

```sh
leaf=typecheck/kink/upstream/checked-facts/effect-inputs
bun typecheck/kink/upstream/checked-facts/build-native.ts "$leaf/native.rs" "$leaf/.native-oracle"
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --locked --jobs 2
```
