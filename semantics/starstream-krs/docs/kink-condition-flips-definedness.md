# KINK condition flips and derived definedness guards

The reproducer below uses the former Starstream source definition. [Archived verdicts](legacy-execution.lock)

KINK's automatic condition flips can propose a mutant whose definedness guards differ from the guards KRS derives for the edited rule.
The judge refuses those candidates as `derived-mismatch`.
Both refusals from the Starstream fixture parity baseline reproduce with the pinned k-rust revision `69d19e5b4a`.

## Reproduce

From `semantics/starstream-krs`, save this manifest as `kink/.kink-flow/guard-refusal-focus/FLOW.toml`.
Run `krs kink coverage --corpus kink/.kink-flow/guard-refusal-focus --tier 2 --output text`.
The focused run emits the report and exits with status 3, with two other flips reported as unknown.
Look for the `derived-mismatch` entries below.

```toml
[spec]
krs = { package = "starstream-krs", definition = "main" }

[corpus]
root = "../../../../.."

[[program]]
id = "starstream-to-wasm/tests/inputs/events.star#simple-emit"
file = "starstream-to-wasm/tests/inputs/events.star"
inputs = { script_entry = "starstream:test:Simple Emit" }

[[program]]
id = "starstream-to-wasm/tests/inputs/import_public_key.star#invoke"
file = "starstream-to-wasm/tests/inputs/import_public_key.star"
inputs = { arguments = [{ RecordValue = { fields = { dummy = 17 } } }] }
```

| Candidate | Edited condition | Observed mismatch |
| --- | --- | --- |
| `flip--trim--IntGreater` | Negate `string::length(name) > 0` before taking a substring at `length - 1`. | KRS derives the missing lower bound `0 <= length - 1`. The negated condition conflicts with that bound. |
| `flip--run_ledger_record_script--atom` | Negate `map::in_keys("dummy", fields)` before fetching the field. | KRS derives key membership for the lookup. The negated condition conflicts with membership. |
| `flip--floor_quotient_1+floor_quotient_2--IntLess` | Negate the negative-divisor test before evaluating Euclidean remainder. | Mutant admission for the expanded arithmetic definition reports a missing derived `rhs != 0` guard. A nonzero, positive divisor could exercise the edited branch. |
| `flip--compare_variable+follow_bound_type--atom` | Swap the membership guards that distinguish a bound and an unbound type variable. | On the original unsigned match, the queried variable is absent from `bindings`. The flip steers it to `map::get(bindings, other)`. The evaluator returns two indeterminate leaves and KINK reports `unknown`. |

## Requested behavior

Re-derive definedness guards for a synthesized flip before presenting it as a coverage target.
Report flips that contradict a required guard separately from flips that can be evaluated once their derived guards are present.
Keep the judge's refusal for invalid mutants.
In the first two cases, adding a Starstream program cannot resolve the contradiction.
A positive, nonzero divisor remains an admissible input for the third mutant.
