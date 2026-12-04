# Failed-call cleanup at the completion target

The fixture and source-fed checked guest are shared with the earlier host failure comparison.
The native observer builds from the completion target in `docs/semantics-roadmap.toml` and attests its executable and source digests.
At `583a8b2511f3ada84e9d10e2977b357e8bbc468a`, the failed call leaves zero effect frames.
The checked guest also closes its effect scopes after the trap.
The required comparisons check the outcomes, application event counts, and remaining effect frame or scope counts for three independently observable invocations.

The native snapshot also records all four refused follow-ups in a Store with a previous failed call, even when the harness clears the effect stack explicitly.
Fresh Stores still return successfully for the healthy call and trap on the unhandled `Keep` probe.
The native Store re-entry behavior stays scoped to the snapshot. The earlier audit target retains its own measured frame counts. [Source fixture](../reentry.star) · [Earlier pin](../target-pin/README.md)

Run from `semantics/starstream-krs` with the configured `KRS` executable.

```sh
leaf=integration/kink/host-failure/completion-target
bun integration/kink/host-failure/target-pin/build-native.ts --completion-target
"$KRS" kink emit --corpus "$leaf"
bun progress.ts run integration "$leaf" compare --locked --jobs 2
```

Set `STARSTREAM_COMPLETION_HOST_FAILURE_ORACLE` to reuse an attested binary for this pin.
