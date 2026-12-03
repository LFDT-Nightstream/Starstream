# Closed applications in condition-flip reports

The reproducer below uses the former Starstream source definition. [Archived verdicts](legacy-execution.lock)

Tier-two coverage reports seven event-argument flips from the original audit baseline as `unknown` with reason `open-application`.
Each original execution has a comparable end and emits typed events.
The flip negates a range guard on the only matching `EventArgument` equation for that parameter width.
An in-range, concrete value then has no applicable equation in the mutant.

## Reproduce

Use the Starstream KRS definition and retain these program entries from `kink/FLOW.toml` in a focused corpus.

- `starstream-to-wasm/tests/inputs/events.star#main`
- `semantics/starstream-krs/kink/parameterized/ordered-events.star`
- `starstream-to-wasm/tests/inputs/token_mint_burn.star`
- `starstream-to-wasm/tests/inputs/effect_raise_params.star#test`

Run `krs kink coverage --corpus <focused-corpus> --tier 2 --output json`.
Inspect `families.flips.items` for the seven `*_event_argument` flips.
For example, `flip--signed32_event_argument--IntGreaterEqual` records a concrete residual application equivalent to `eventArgument(one: i32, 1)`.
The runner reports a stuck leaf and indeterminate leaves, so it cannot compare the mutant's final projection.

The expanded corpus reproduces the same issue for `flip--unsigned64_event_argument--FitsTokenWidth`.
Use `semantics/starstream-krs/kink/parameterized/token-addition-high-bit.star` to reach the residual application `eventArgument(value: u64, 9223372036854775809)`.

The same report appears when the flips `flip--last_declared_initializer--atom` and `flip--next_declared_initializer--atom` negate the field membership tests used to evaluate named variant initializers.
Use `semantics/starstream-krs/kink/parameterized/match-named-variant.star#invoice` to reproduce it.
For the second flip, the residual application is `declaredFieldInitializers(amount: i64, fee: i64, amount |-> 40 fee |-> 2)`.

## Requested behavior

Consider reporting when every feasible mutant path fails to complete because the edited function has no matching equation on a closed input.
Keep ordinary solver uncertainty and symbolic residual applications distinguishable from that result.
This would let an audit identify witnesses that demonstrate loss of a concrete execution even when the mutant has no final value to compare.
