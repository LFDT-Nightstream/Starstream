# Qualified value and pattern lookup

Four original compiler inputs distinguish an absent namespace from an absent variant of a known enum. The required checker comparison covers E0017 for bare qualified values, calls, and match patterns, and E0001 for an unknown member of a known enum. Controls cover a real UTXO constructor and rejection of an absent callable owner before analyzing its arguments.

The query records both diagnostic families. The native comparison keeps its diagnostic-family projection. The authored mutation run compares the checker outcome and rejection reason, so two rejected ends can differ. Each of the four mutants was killed by its saved original on a fresh checker emission.

| Original compiler test | Baseline reason | Mutated reason |
| --- | --- | --- |
| `unknown_enum_error` | `unknown-namespace` | `unbound-name` |
| `unknown_namespace_lowercase_error` | `unknown-namespace` | `unknown-constructor` |
| `unknown_struct_pattern_error` | `unknown-namespace` | `unbound-name` |
| `unknown_enum_variant_error` | `unbound-name` | `unknown-namespace` |

Run from `semantics/starstream-krs` with the native checker oracle built and `KRS` set.

```sh
corpus=typecheck/kink/upstream/diagnostics/qualified-values
"$KRS" kink emit --corpus "$corpus"
bun progress.ts run typecheck "$corpus" compare --locked --jobs 1
bun progress.ts run typecheck "$corpus" coverage --tier 1 --depth 1
bun progress.ts run typecheck "$corpus" query --locked
bun progress.ts run typecheck "$corpus" run --locked --jobs 2 --compile-workers 2
```
