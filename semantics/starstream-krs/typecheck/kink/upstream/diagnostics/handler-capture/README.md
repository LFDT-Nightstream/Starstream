# Handler capture source checking

The cases exercise the source graph checker with pinned native revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
The two original capture cases are byte-identical to the checked-in native code-generation fixtures.
The other inputs are scope and diagnostic controls.

The required static comparison checks the checker phase and ordered diagnostic codes with their source module.
It covers assignment type mismatch, immutable assignment, missing names in and around the handler, and explicit disclosure on a public assignment.
The two shadowing controls require a published checked graph and compare accepted source checking.

The original immutable enclosing read and the scalar bound by tuple destructuring both check successfully and publish capture slots. The guest witnesses exercise both exact sources. [Source-derived capture](../../../../../interpret/kink/source-handler-capture/README.md)

The four scalar mutable captures now publish a checked artifact. The required static peer agrees with pinned native source acceptance, including the W0001 warning on disclosure of the public capture.
The narrowed resource receiver remains a report-only publication difference. Native source checking accepts it. KRS reports `unsupported/handler-capture` and publishes an empty graph.
[Mutable guest execution](../../../../../interpret/kink/source-handler-capture/live-places/README.md) and native lowering are separate observations.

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
