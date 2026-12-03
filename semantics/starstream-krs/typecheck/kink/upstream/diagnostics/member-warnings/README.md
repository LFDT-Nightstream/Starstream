# Resource and embedded-test warning owners

The pinned native peer and both regular KRS checker entry points compare diagnostic phase, ordered codes, and module ownership.
Single-file controls exercise both checker facets.
The cross-module case exercises the graph facet and assigns the same test description and declaration position to two different source modules.

The KRS adapter also checks the ordered typed warning owners against the controls.
It checks the public and ABI member names, the checked private-method identity, all five supported token member kinds, and the source declaration positions of repeated named and anonymous tests.
These ownership assertions are separate from the native raw-code comparison.
Native source labels and byte spans remain a separate observation.

The refusal controls verify warnings through the first failing resource member and recovery after an embedded test body failure.
The existing resource declaration boundary is documented by `fixtures/resource-recovery-gap.star`, outside the agreeing corpus.
Pinned native checks its later independent declaration and returns W0001, W0001, E0001.
KRS stops after the failed resource method and returns W0001, E0001.

Use the native oracle with the pinned `--disclosure-warning-diagnostics` mode from the sibling disclosure warning corpus.
On a cold KRS cache, warm both checker facets before the timed peer comparison.

```sh
leaf=typecheck/kink/upstream/diagnostics/member-warnings
bun typecheck/run.ts "$leaf/fixtures/test-ownership.star" >/dev/null
bun typecheck/run.ts --entry "$leaf/fixtures/test-ownership.star" >/dev/null
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 1
"$KRS" kink compare --corpus "$leaf" --jobs 1 --locked
```
