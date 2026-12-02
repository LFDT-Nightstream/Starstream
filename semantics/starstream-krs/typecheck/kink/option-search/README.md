# Option match exhaustiveness

This flow uses the same four Option sources as the algorithm corpus.
The comparison reads native acceptance or the exact checker refusal reason and compares it with the unique final state of the ordinary KRS checker definition. [Algorithm sources](../algorithm-upstream/FLOW.toml) · [Observation adapter](observe.ts)

| Case | Expected observation |
| --- | --- |
| `option/all-variants` | Accepted. |
| `option/wildcard` | Accepted. |
| `option/missing-some` | `non-exhaustive-match` (`E0027`). |
| `option/redundant-none` | `unreachable-pattern` (`E0028`). |

The adapter requires exhaustive search with exactly one final state.
Accepted states must contain a checked script. Rejected states must have an empty typed artifact and one of the two exhaustiveness reasons.
The ordinary `krs run` reports three defined states for the accepted sources and two for the rejected sources in the pinned toolchain. [KRS reproducer](../../../docs/krs-run-search-unit-enum.md)

The checker instantiates the prelude's `Option<T>` as an enum with unit `None` and one-field `Some`.
Its pattern rules infer the payload from the scrutinee and reuse typed enum field bindings.
In the KRS artifact, `None` uses index 0 and `Some` uses index 1. A wildcard lowers to the remaining indices after the subject is evaluated once.
Option expression constructors and executable enum-valued results remain outside this flow. [Native prelude](../../../../../starstream-compiler/src/typecheck/builtins.rs#L126) · [Nested specialization disagreement](../../../docs/semantics-review.md#native-nested-option-pattern-specialization)
