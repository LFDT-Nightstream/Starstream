# Handler capture source checking

The cases exercise the source graph checker with pinned native revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
The two original capture cases are byte-identical to the checked-in native code-generation fixtures.
The other inputs are scope and diagnostic controls.

The required static comparison checks the checker phase and ordered diagnostic codes with their source module.
It covers assignment type mismatch, immutable assignment, missing names in and around the handler, and explicit disclosure on a public assignment.
The two shadowing controls require a published checked graph and compare accepted source checking.

The original immutable enclosing read and the scalar bound by tuple destructuring both check successfully and publish capture slots. The guest witnesses exercise both exact sources. [Source-derived capture](../../../../../interpret/kink/source-handler-capture/README.md)

The publication check reports the observed split for five well-typed captures.
Native source checking accepts them.
KRS stops with `unsupported/handler-capture` and an empty checked graph.
The KRS adapter verifies the refusal and the preserved W0001 warning in the public capture case.
Native receives the same source through the existing source-checking oracle.
The report-only rows record the different phases without awarding checker agreement.
Mutable capture policy, source labels, and byte spans are separate observations.

Use the pinned native oracle's `--disclosure-warning-diagnostics` mode.
Run from the Starstream KRS workspace.

```sh
leaf=typecheck/kink/upstream/diagnostics/handler-capture
bun "$leaf/verify-inputs.ts"
bun typecheck/run.ts --entry "$leaf/fixtures/local-shadow.star" >/dev/null
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 1
"$KRS" kink compare --corpus "$leaf" --jobs 1 --locked
```
