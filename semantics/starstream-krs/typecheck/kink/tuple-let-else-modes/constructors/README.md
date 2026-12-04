# Constructor patterns in ordinary tuple let-else

The checker compares direct, annotated, grouped, helper-call, conditional, and closed lexical-alias initializers.
Refusal controls cover known non-tuple shape, wrong tuple arity, invalid constructor arity, fallback divergence and scope, and incompatible conditional branches.

The [native receipt](NATIVE-RECEIPT.json) pins exact sources and diagnostics.
The [baseline receipt](BASELINE-RECEIPT.json) records the original ordinary tuple witness.
The [guest comparison](../../../../interpret/kink/tuple-let-else-modes-guest/constructors/FLOW.toml) reuses these source files.
The [alias baseline receipt](ALIAS-BASELINE-RECEIPT.json) records both former alias discrepancies.
The controls distinguish a same-arity tuple member mismatch (E0008) from an outer shape mismatch or ordinary write (E0003).
The [direct leaf](alias-hill-climb/FLOW.toml) exercises the two former boundaries with focused mutations.


From the Starstream semantics workspace, set `STARSTREAM_MODULE_CHECK_ORACLE` and run
`"$KRS" kink compare --corpus typecheck/kink/tuple-let-else-modes/constructors --jobs 3`.
