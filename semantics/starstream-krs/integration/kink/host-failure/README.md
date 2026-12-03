# Host failure and fresh invocation

The derived fixture raises an unhandled `Reject` effect while a `Keep` handler is registered.
The required peer compares three observations from the same Starstream source.
The first invocation traps without an application event.
A separate healthy invocation returns and emits one event.
A separate probe traps on unhandled `Keep` without an event. [Fixture](reentry.star) · [KINK flow](FLOW.toml)

The native observer uses Starstream `9a13dc8aa368549756f0fbbe559b12cc45ca9f3f`, which includes the runtime's failed-call effect-frame cleanup.
The first trapped invocation leaves empty native instance and effect stacks.
A retry on the original instance and a call on a new instance of the same component both refuse in independently prepared failed Stores with `cannot enter component instance`.
The explicit-clear control still sees that refusal.
The fresh native invocations each use a fresh Store. [Native observer](native.rs)

The KRS observer checks that the trap unwinds its guest effect scope and leaves a pending export invocation unexecuted.
The fresh KRS observations each start a new invocation.
The peer compares termination, application event counts, and the count of remaining effect scopes.
Wasmtime's refused Store re-entry remains a native observation.
Host calls into a suspended or active guest and resource state on rejected callbacks are separate boundaries. [KRS observer](observe.ts)

Run from `semantics/starstream-krs` with `KRS` configured.
Set `CARGO_TARGET_DIR` to reuse an existing build target.
A previously built observer can be provided through `STARSTREAM_NATIVE_REENTRY_ORACLE`.

```sh
bun integration/kink/host-failure/build-native.ts
"$KRS" kink emit --corpus integration/kink/host-failure
bun progress.ts run integration integration/kink/host-failure compare --locked --jobs 1
```
