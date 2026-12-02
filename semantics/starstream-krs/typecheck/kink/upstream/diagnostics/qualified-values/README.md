# Qualified value and pattern lookup

Four original compiler inputs distinguish an absent namespace from an absent variant of a known enum. The required checker comparison covers E0017 for bare qualified values, calls, and match patterns, and E0001 for an unknown member of a known enum. Controls cover a real UTXO constructor and rejection of an absent callable owner before analyzing its arguments.

All six cases were comparable at Tier 1, with no data findings. The query records both diagnostic families. Four authored mutants were killed. Three were distinguished by the first candidate and the last by the second candidate.

Run from `semantics/starstream-krs` with the native checker oracle built and `KRS` set.

```sh
corpus=typecheck/kink/upstream/diagnostics/qualified-values
"$KRS" kink emit --corpus "$corpus"
bun progress.ts run typecheck "$corpus" compare --locked --jobs 1
bun progress.ts run typecheck "$corpus" coverage --tier 1 --depth 1
bun progress.ts run typecheck "$corpus" query --locked
bun progress.ts run typecheck "$corpus" run --locked --jobs 2 --compile-workers 2
```
