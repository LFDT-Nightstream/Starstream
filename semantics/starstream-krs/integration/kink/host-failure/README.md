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

At the goal pin `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`, the unchanged fixture leaves one effect frame after the initial unhandled `Reject` in each failed Store.
The refused follow-ups retain that frame unless the harness clears it explicitly.
The explicit-clear follow-up still refuses entry.
The invocation outcomes and application event counts match the later receipt in all six runs. [Target-pin discrepancy](target-pin-discrepancy.json) · [Locked target-pin comparison](target-pin/README.md)

The pinned runtime pops the instance frame and propagates the call error before it checks the effect stack.
The cleanup commit truncates the stack to its entry depth before propagating the error and retains the push/pop imbalance check.
The commit describes the retained frames as visible to the embedder in the poisoned Store. Its cleanup covers excess frames. Restoring popped frames and undoing changes to an outer handler frame remain outside this change. [Runtime cleanup](https://github.com/LFDT-Nightstream/Starstream/commit/f5aff34e776d0a3ac932567cf9b4c41904212e55)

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
