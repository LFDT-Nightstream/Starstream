# Resource writes before a same-instance callback rejects

The coordinator raises `Hooks::Change` under its own handler.
The callback constructs a `Counter` at 7, calls its typed setter with 17, and emits the typed getter result.
The returning control then resumes the same raiser, which emits 99.
The rejecting source adds only `raise Reject();` after the getter event.
That unhandled nested effect makes the active handler call fail.
Both sources start from a fresh guest invocation.

The peer compares termination, ordered application events, and the staged resource's registered `set` and `get` methods against pinned Starstream `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
The returning case also compares the logical yield point 1 and storage value 17.
The native observer gets these through the ordinary output storage export in the same Store.
KRS observes the returned checkpoint of the instance used by the interpreter.

On rejection, both peers emit only 17, report the unhandled effect, and still observe a staged resource with those method registrations.
The KRS observer checks that the handler enters on the raising coordinator, writes value 17 to its staged Counter while active, and traps before a handler return or raiser resume.
The terminal configuration closes the effect scopes, retains the suspended Counter with temporary storage 17, and publishes a trapped outcome.
The native observer sees no active instance frames, one restored effect frame owned by the original raising component, and one undropped resource context.
The staged Counter occupies a separate component instance in the same Store.
Entering its storage export after the trap fails with `cannot enter component instance`.
The pinned dispatcher restores its effect stack before propagating the call error. [Runtime](../../../../../../starstream-runtime/src/lib.rs#L532)

The common rejected observation ends at staged method registrations and application events.
Post-trap storage and effect-stack observations retain their implementation-specific boundaries.
The resource is created inside the callback.
The inputs contain no previously persisted UTXO and exercise no ledger commit or rollback.

Run from `semantics/starstream-krs` with the configured `KRS`.
Set `STARSTREAM_PINNED_REPO` to reuse a verified archive.
Set `STARSTREAM_CALLBACK_RESOURCE_ORACLE` to choose an existing pinned executable.

```sh
leaf=integration/kink/host-effect-reentry/resource-write
bun "$leaf/build-native.ts"
bun "$leaf/generate.ts"
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --locked --jobs 1
"$KRS" kink query --corpus "$leaf" --full --no-explain --locked
```
