# Integer arithmetic hill-climb

This campaign uses 25 cases from the pinned overflow corpora through KINK's shared case root.
It exercises checked upper and lower bounds, unchecked narrowing, quotient and remainder with a negative divisor, native signed division overflow, and traps from discarded expressions.
The referenced case documents retain their native provenance, exact arguments, overflow policy, and expected results.

The pattern list checks explicit guest returns and integer traps.
The mutation list changes arithmetic rules one at a time and compares the final outcome and typed guest result.
The manifest puts likely distinguishing cases first, followed by nearby cases covering the other outcomes.

## Coverage and pattern results

Tier 1 found all 25 programs comparable, and their 24 declared case expectations held.
The u64 maximum multiplication return is asserted by its pattern.
All eight patterns hit on their named cases, including the three trap patterns that match the actual invocation and its arguments.

The selected cases fired all 16 typed minimum and modulus equations and 17 of the 23 equations in `interpret/src/integer.rs`.
The four ordering equations belong to comparison coverage.
The `left_trap` and `right_trap` equations of `EvaluateInteger` remain unmatched because the only caller supplies two values and the runtime propagates operand traps before that call.
The false outcome of `wrapping_result`'s modulus guard has no witness because every declared integer width has a nonzero modulus.

The full definition consistency check completed with zero baseline findings and no assumed joins.
All eight authored mutations were distinguished on their first candidate under the outcome projection.
The coverage command reports rule firings and guard outcomes at tier 1.
The lock records the mutation and query verdicts.

## Replay

Run from `semantics/starstream-krs` with `KRS` set to the configured executable.
Prepare the five overflow corpora with their existing generators first.

```sh
campaign=interpret/kink/overflow/hill-climb
"$KRS" kink coverage --corpus "$campaign" --tier 1 --output json
"$KRS" kink query --corpus "$campaign" --locked
"$KRS" kink check --corpus "$campaign" --mutations "$campaign/MUTATIONS.toml"
"$KRS" kink run --corpus "$campaign" --locked --jobs 2 --compile-workers 2
```
