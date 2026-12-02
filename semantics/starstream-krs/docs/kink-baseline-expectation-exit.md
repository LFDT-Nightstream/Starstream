# Report inconclusive baseline expectations in KINK’s exit status

At the pinned k-rust revision `69d19e5b4ad58098c3338947be32229ab6a20e2c`, `krs kink run --baselines-only` can exit `0` when a case explicitly requires a declared end class and KINK reports its expectation as `inconclusive`.

The [compound-results corpus](../interpret/kink/compound-results/FLOW.toml) reproduces this after removing `reason` from the `checked-guest-result` comparison and the generated case expectations. The interpreter’s `refused` end reads both `outcome` and `reason`. With only `outcome` and `guest_outcome` projected, KINK observes a completed guest return and cannot rule out the declared `refused` end. The case requires `class = "finished"`.

```sh
leaf=interpret/kink/compound-results
"$KRS" kink run --corpus "$leaf" --baselines-only --output json > result.json
status=$?
jq '.programs[] | {id, verdict: .expectation.verdict, finding: .declared_end.finding}' result.json
printf 'Exit %s\n' "$status"
```

All four cases report `verdict: "inconclusive"` and `finding: "end-undecided"`. The command exits `0`. The Starstream progress runner detects those expectation rows and records exit `3`.

Return exit `3` when any required baseline expectation remains inconclusive, including under `--baselines-only` and `--locked`. In this reproducer, retaining `reason` in the projection lets KINK classify the declared end and decide the baseline expectations.
