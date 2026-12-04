# Prelude results of source helpers

The source checker records the declared result of a helper as a `TypeRef`.
A result such as `Result<(Option<bool>, bool), Inner>` retains the source name of `Inner` through local calls, named imports and namespace-qualified calls.
The published checked helper and import expose the structural result layout used by the guest.

The native implementation compares module, error code and kind at the frozen Starstream revision.
The KRS observer separately inspects the checked helper, callable scope and resolved imports after a successful check.
Refusal cases check the diagnostic for an invalid call argument or a foreign constructor in an otherwise uncovered result arm.
The [guest corpus](../../../interpret/kink/enum-payload-record-matches/closed-prelude/FLOW.toml) compares the local, named-import and namespace-import programs with Wasmtime on the same source graphs.

```sh
bun progress.ts run typecheck typecheck/kink/prelude-helper-result compare --jobs 3 --locked
```

`STARSTREAM_MODULE_CHECK_ORACLE` selects the executable whose hash is checked by the observer.
The guest comparison takes the pinned single-source observer via `STARSTREAM_ENUM_PAYLOAD_GUEST_NATIVE` and the source-graph observer via `STARSTREAM_ENUM_PAYLOAD_WORKSPACE_NATIVE`.
Produce the latter from the same prepared native archive with `bun interpret/kink/disclosure-execution/build-native.ts <archive> <output-directory> workspace`.
