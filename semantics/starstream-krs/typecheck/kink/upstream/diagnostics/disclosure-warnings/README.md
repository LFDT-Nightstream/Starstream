# Disclosure warning diagnostics

The three original cases use the unchanged compiler test inputs recorded in the upstream corpus.
`verify-inputs.ts` verifies their bytes against those entries.
The remaining cases control warning order around body errors, nested disclosure multiplicity, expression visibility, recovery across declarations, and diagnostic ownership across modules.

The KRS peer collects the real checker warning sidecar through `typecheck:main` and `typecheck:graph`.
The native peer independently calls `typecheck_program` and `typecheck_modules`.
Single-source cases exercise both entry points, and the multi-module cases exercise the graph in isolation.
The projected report records each checker's phase, ordered warning and error codes, and source module identifiers.
The existing fixture transport carries these reports as one canonical JSON string.
Repeated equal warnings are distinguished by their count in this observation.
The source-label comparison retains the exact W0001 primary ranges on the three originals and nested, repeated and cross-module controls. The original single-file native snapshots retain the rendered warning diagnostics. [Source labels](source-labels/README.md)

Run from the Starstream KRS workspace.
Point `STARSTREAM_NATIVE_ORACLE` at the native oracle built against the pinned upstream compiler with `--disclosure-warning-diagnostics` available.
The mode belongs to the existing `starstream-native-oracle` executable and uses only source checking.
On a cold KRS cache, warm both checker facets with the accepted original before starting the timed peer comparison.

```sh
leaf=typecheck/kink/upstream/diagnostics/disclosure-warnings
bun "$leaf/verify-inputs.ts"
bun typecheck/run.ts "$leaf/fixtures/disclose_public_value_warns.star" >/dev/null
bun typecheck/run.ts --entry "$leaf/fixtures/disclose_public_value_warns.star" >/dev/null
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 1
"$KRS" kink compare --corpus "$leaf" --jobs 1 --locked
```
