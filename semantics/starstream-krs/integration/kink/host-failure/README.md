# Host failure and fresh invocation

The derived fixture raises an unhandled `Reject` effect while a `Keep` handler is registered.
The required peer compares three observations from the same Starstream source.
The first invocation traps without an application event.
A separate healthy invocation returns and emits one event.
A separate probe traps on unhandled `Keep` without an event. [Fixture](reentry.star) · [KINK flow](FLOW.toml)

The native observer uses the pinned runtime harness.
In the failed Store, the native instance stack is empty and one effect frame remains.
A retry on the original instance and a call on a new instance of the same component both refuse in independently prepared failed Stores with `cannot enter component instance`.
The refusal also occurs when the observer explicitly clears the remaining effect frame before the next call.
The fresh native invocations each use a fresh Store. [Native observer](native.rs)

The KRS observer checks that the trap unwinds its guest effect scope and leaves a pending export invocation unexecuted.
The fresh KRS observations each start a new invocation.
The peer compares termination and application event counts.
Native physical cleanup, host calls into a suspended or active guest, and resource state on rejected callbacks remain open. [KRS observer](observe.ts)

Run from `semantics/starstream-krs` with `KRS` configured.
Set `CARGO_TARGET_DIR` to reuse an existing build target.
A previously built observer can be provided through `STARSTREAM_NATIVE_REENTRY_ORACLE`.

```sh
bun integration/kink/host-failure/build-native.ts
"$KRS" kink emit --corpus integration/kink/host-failure
bun progress.ts run integration integration/kink/host-failure compare --locked --jobs 1
```
