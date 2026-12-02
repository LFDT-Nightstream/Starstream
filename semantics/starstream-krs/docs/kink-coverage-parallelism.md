# Parallel condition-flip coverage in KINK

The former Starstream execution corpus had 546 cases. Changing the arithmetic rules invalidated its earlier execution cache. The default coverage replay took about 57 minutes in that checkout. Several derived guard flips examined all 533 comparable cases. Live results were visible in the cache, while the command withheld its report until the run finished. [Archived verdicts](legacy-execution.lock)

The timing used the following commands in the former execution corpus.

```sh
"$KRS" kink coverage --corpus kink --output text
"$KRS" kink run --corpus kink --jobs 5 --compile-workers 3 --progress --output verdicts
```

At k-rust revision `69d19e5b4a`, `run` exposes a bounded program pool, compile workers, and progress. The derived path in `kink/crates/kink-flow/src/search/session.rs` initializes `Search` with `jobs: None`, uses default progress, and invokes each search in order. The two commands use a common outcome record format.

Expose the authored search's scheduling and progress options for derived coverage. Start with bounded parallel program runs within a flip and a progress count for completed flips. Preserve recorded-killer priority, the canonical order of witnesses, outcome cache keys, and the resulting lock. A replay using multiple workers should produce the same rule, requirement, and flip verdicts and byte-identical lock as the sequential replay.

## Query witness selection

The canonical Starstream corpus declares exact expected results for individual cases. With 292 cases, an uncached query took about eight minutes and reported 24,680 pattern/program pairs for 291 explicit claims across 163 patterns. Many of the checks precede the first hit in corpus order even when the query has already found a hit among a pattern's explicitly named programs. At the pinned k-rust revision, `kink/crates/kink-flow/src/query.rs` checks the claims first and walks the corpus to choose the obligation witness.

Offer an opt-in witness policy for non-full queries that tries a recorded witness first, then confirmed hits on explicitly named programs in corpus order. Fall back to the existing walk when neither yields a witness. This preserves every explicit-claim verdict and the existing exhaustive behavior for `--full` and negative obligations. A locked replay should produce stable results with the policy enabled.
