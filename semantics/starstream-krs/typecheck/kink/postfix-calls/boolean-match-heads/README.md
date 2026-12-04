# Boolean matches in postfix call heads

The required comparison replays 19 exact sources with the frozen completion checker and `starstream-typecheck:graph`.
Complete Boolean match heads with scalar or trap results reject E0029.
Incomplete and redundant matches report E0027 and E0028 before the call classifies the result.
An intrinsic arm name error precedes exhaustiveness, including in an ordinary match.
An ordinary complete Boolean match still publishes a checked graph.
The grouped helper call publishes the entry module's exact `inc` target with the typed argument `i64(3)` and result `i64`.

The observers verify the staged source bytes against the [exact receipt](EXACT-RECEIPT.json).
The native graph oracle emits diagnostics.
The KRS observer also asserts the grouped call artifact recorded in the receipt.
The computed callable admission cases remain in the parent postfix corpus.
The grouped helper-shadow discrepancy belongs to the existing helper-name pattern defect.

Run the pinned comparison from `semantics/starstream-krs`.

```sh
export STARSTREAM_MODULE_CHECK_ORACLE=/path/to/frozen/module-check
krs kink compare --corpus typecheck/kink/postfix-calls/boolean-match-heads
```

The [direct rules](direct/FLOW.toml) observe the rejected E0027 witness and exercise one mutation that removes Boolean finite coverage.
