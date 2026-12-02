# Control-flow type join diagnostics

The five inputs reproduce the original typechecker programs byte for byte.
The native observer reads the compiler's exact error code.
The KRS observer verifies that the refusal came from the conditional or match-arm join and requires an empty checked artifact before reporting `E0008`. [Original programs](../../FLOW.toml) · [Observer](observe.ts)

The checker infers branch and arm result types before applying the enclosing assignment or function result constraint.
Explicit `return` expressions still use the enclosing function's declared type.
The two `if` cases require `branch-type-mismatch`. The three `match` cases require `match-arm-type-mismatch`. [Join rules](../../../../src/plan.rs) · [Match-arm rules](../../../../src/control.rs)

The observer starts each case with the ordinary checker endpoint.
For the enum variant order case, it uses exhaustive final search if the pinned runner reports multiple defined states.
The search must complete with a unique rejected state and the expected match-arm reason. [KRS tool issue](../../../../../docs/krs-run-search-unit-enum.md)

This comparison is evidence for the diagnostic code and checker phase. The existing native snapshots retain the rendered diagnostic and its source spans. [Native snapshot inventory](../../../../../docs/kink-upstream-migration.toml)
