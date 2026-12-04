# Callback rejection after writing a restored UTXO

The fixture constructs and saves a `Counter` at suspension 1 with value 7.
Each case restores that checkpoint in a fresh guest.
Two coordinators take a borrowed handle to the restored resource and call its typed setter before raising `Hooks::Change`.
The setter stores and returns 17.
The selected handler emits 81, then either returns to the raiser or raises an unhandled `Hooks::Reject`.

The returning peer compares events `[17, 81, 99]` and the restored resource's active point and value after a getter call.
The rejecting peer compares events `[17, 81]`, the unhandled-effect outcome, and the original loaded point and value.
KRS closes its effect scopes, keeps the suspended resource with temporary value 17, and leaves the queued getter unexecuted.
Pinned native Starstream retains one effect frame and an undropped resource, with no active instance frames.
Its storage export refuses entry after the rejection.
An independent restore of the saved checkpoint reads 7 on both sides.

The same-instance return control calls the coordinator twice on the retained handle, observes `[17, 81, 99, 17, 81, 99]`, and reads 17.
The same-instance rejection control observes only `[17, 81]`. Native attempts the queued follow-up and Wasmtime refuses entry. KRS halts the guest with the follow-up and getter still queued.
The shared follow-up observation records that no second guest work runs. The native admission error, retained effect frame, and KRS queue and temporary storage remain distinct peer assertions.

Wasmtime 51.0.0 poisons the component store after an unrecoverable trap. Its component call preparation rejects further entry into that store, including calls through the separate UTXO provider instance.
This accounts for the native refusal before the next guest call. [Wasmtime store state](https://docs.rs/crate/wasmtime/51.0.0/source/src/runtime/component/store.rs) · [Wasmtime component entry](https://docs.rs/crate/wasmtime/51.0.0/source/src/runtime/component/concurrent.rs)

The retained frame is separately explained by Starstream's pinned call wrapper, which pops the instance frame and propagates failure before balancing the effect stack. A later Starstream change truncates that stack before propagating the error. This comparison uses the original pin. [Pinned call wrapper](https://github.com/LFDT-Nightstream/Starstream/blob/87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a/starstream-runtime/src/lib.rs#L395-L440) · [Post-pin effect-frame cleanup](https://github.com/LFDT-Nightstream/Starstream/commit/f5aff34e776d0a3ac932567cf9b4c41904212e55)

The rejecting follow-up case also runs a group of independent restorations. A rejection sees the saved value 7 and emits `[17, 81]`. A fresh getter reads that same checkpoint at point 1 with value 7. Another fresh restoration accepts two returning coordinator calls and leaves the active value 17.
Every restoration in the group uses the original saved bytes. Ledger state publication and rollback remain separate observations.

The setter runs before the callback.
A write inside a handler that captures UTXO storage remains a separate boundary.

The locked comparison covers all five cases. The runtime observers directly validate the follow-up outcomes and the guest queue.
The existing three structural patterns keep their original scope. [Follow-up structural patterns](same-instance-patterns.toml)

Run from `semantics/starstream-krs` with `KRS` configured.
The default native binary is built against pinned Starstream `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
Set `STARSTREAM_PINNED_REPO` to reuse a verified archive or `STARSTREAM_PERSISTED_CALLBACK_ORACLE` to choose a pinned executable.

```sh
leaf=interpret/kink/host/persisted-callback
bun "$leaf/build-native.ts"
bun "$leaf/generate.ts"
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --locked --jobs 1
"$KRS" kink query --corpus "$leaf" --full --no-explain --locked
```

## Completion target

The [completion receipt](completion-target.toml) records the same five inputs at Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.
The native probe now observes zero remaining effect frames for both rejecting inputs.
The independent checked guest also requires zero scopes for these inputs.
This is a separate state assertion on the same two cases.
The shared projection still compares the original checkpoint, events, completion and fresh recovery.
The native store still refuses the attempted re-entry after a trap.

To build and replay the completion observer from `semantics/starstream-krs`, set `STARSTREAM_COMPLETION_PERSISTED_CALLBACK_ORACLE` to the output path.
The builder writes an adjacent provenance file from the exact native source and pinned runtime test harness.
Provide a fresh KINK comparison cache for the selected observer.

```sh
leaf=interpret/kink/host/persisted-callback
export STARSTREAM_COMPLETION_PERSISTED_CALLBACK_ORACLE="$PWD/$leaf/.native-completion-oracle"
bun "$leaf/build-completion.ts"
bun "$leaf/generate.ts"
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --lock "$PWD/$leaf/completion-target.lock" --locked --jobs 1 --cache "$(mktemp -d)"
```
