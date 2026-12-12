# Starstream semantics review at 4903051da

The [evidence register](semantics-review.toml) preserves the 47 tasks, 76 distinct finding IDs and dependency edges of the original review plan.
The [architecture overview](architecture.html) explains which models and observers contribute to each comparison.
This audit reviewed committed sources, fixtures and recorded results, then reran selected tests.
It did not rerun every corpus or establish a refinement theorem.

| Assessment | Tasks | Meaning |
| --- | ---: | --- |
| Covered | 27 | The cited controls address the stated behavior within the named domain. |
| Partial | 19 | At least one obligation still lacks sufficient evidence or needs a design decision. |
| Deferred | 1 | Wider component emission remains parked. |

These judgments apply to tasks, which can share a finding.
A covered task can rely on a partial prerequisite within a narrower domain.
Paths in the register are relative to the semantics directory.
The finding prefixes identify guest language (L), language evidence (E), native observations (O), checker (T), ledger (D), Cardano (C), interleaving (I), Wasm (W) and specification quality (Q).
The ledger review originally numbered its findings L1 through L13.
The plan uses D for those findings to distinguish them from guest language findings.
Team decisions such as D19 and D23 have a separate numbering scheme.

## What the checks establish

- **Observed implementation mistake.** Before `aecfe0870` the Cardano adapter discarded the first failed reply and the queue suffix.
  [Failure on request zero](../../cardano-ledger-krs/kink/refused/first-height-denied.toml) requires the supplied failure, a trap before the next invocation and an unconsumed reply.
  The [native Store test](../integration/src/bin/starstream-native-oracle/execution.rs) checks that same-Store re-entry fails and that a fresh Store reads the retained reply.
- **Specification controls.** The [focused guest tests](../interpret/review-controls.test.ts) change only the second token ID or the handler's WIT interface.
  The duplicate is refused with the first token intact and no guest entry.
  A fresh ID allows execution.
  Both matching effect fixtures return zero from the continuation, so the tests check handler return and resume values of 42 and 7.
  The changed WIT interface must produce an unhandled effect and leave no active scope.
  These tests inject checked terms and make no claim about source acceptance of the altered terms.
- **Synthetic mutation.** Treating a protected body as a running handler clause breaks the protected-yield case.
  Removing the clause check instead yielded an inconclusive execution.
  That attempted mutation is outside the retained 146 and remains unresolved.
  A mutation count describes sensitivity to the retained edits.
- **Shared assumptions.** The Counter mapping reconstructs roots from guest fields using the native flat-value primitive.
  Process event encoding and transcript folding also use native primitives.
  Source digests pin selected pairs but cannot establish that one representation was derived from another.

## Historical cases requiring stronger observations

The [case register](semantics-review-cases.tsv) joins two earlier lists to locks at the audited revision.
One list contains 57 mutations whose first recorded distinguishing program lacked both a positive query claim and an equal peer view in the earlier review.
The second contains 91 guest programs previously lacking a direct expectation, positive claim or equal peer result.
These lists overlap and do not enumerate all current programs.

| Historical set | Holding expectation | Positive query claim | Equal peer | No such lock evidence |
| --- | ---: | ---: | ---: | ---: |
| 57 mutation witnesses | 30 | 0 | 0 | 27 |
| 91 guest programs | 0 | 1 | 0 | 90 |

Each row uses the original corpus and program ID.
For each program, inspect the lock's query claims for a holding claim, comparison verdicts for equality, then run expectations for a holding expectation, in that order.
The table records the corresponding pattern cells, comparison fields and local expectation fields.
The last column lists fields in the current mutation projections that cite the original program as a killer.
It does not identify which field changed.
A dash indicates no field or ID recorded in that column.
One mutation now cites another program and one is no longer recorded.
Do not transfer their historical verdicts to new inputs.

The 117 gap rows refer to **103 distinct corpus and program pairs**.
This is a queue for review, not a defect count.
It excludes evidence outside those three lock sections, including the three new direct guest tests.
A positive claim may match an intermediate state.
Check the terminal outcome and the affected field before closing a row.
The audit did not refresh broad Tier 2 condition flips.
The earlier Wasm Tier 2 run was interrupted and its prior flip records cannot certify the final changes.

## Recommended order

1. **Check refusal and state preservation first.** Start with the seven refusal cases in the guest queue.
   Extend the duplicate-ID control to missing layouts and bad storage, then check the host and token cases.
   Require a nearby accepted input, the first failing step and the state visible on retry.
2. **Check the observations used by composition.** For the 51 graph cases in the guest queue, group by observable call target, activation and result.
   Prioritize changed target identities and pending continuations.
   Independently reproduce a WIT formal slot and check the constructor assumptions for token loading and attachment before extending replay.
3. **Separate policy decisions from implementation changes.** Decide how to represent a pending raiser, whether explicit detach still belongs in current examples, and what persisted token ownership means.
   Until then, keep clause suspension explicitly unsupported and the five token suffix checks historical.
4. **Refresh only affected evidence.** Recheck each changed projection with its negative control.
   Schedule expensive condition flips separately and retain inconclusive results.
   Revisit full compiler refinement when the Lean translation can cover the relevant definitions.

## Reproduction

Run from the Starstream KRS workspace with the configured KRS binary and Bun.
The register test checks the original plan digest, dependencies, evidence paths and queue keys.
The other tests exercise the local models and adapters.

```sh
bun test docs/semantics-review.test.ts
bun test interpret/review-controls.test.ts interpret/kink/observe-native.test.ts
bun test ../starstream-ledger-krs/session.test.ts ../wasm-krs/scripts/triage-upstream.test.ts
```

During the audit the 11 behavioral tests passed with 85 assertions.
The ledger tests distinguish late submission rejection, which preserves the nonce, from publication fee refusal, which consumes it.
The observer and Wasm tests check missing observations, persistent driver recovery and exact integer comparisons.
