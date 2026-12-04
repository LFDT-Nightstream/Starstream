# Host failure at the target pin

This leaf replays the existing [host failure fixture](../reentry.star) with Starstream `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
The builder uses the existing native observer and in-process test host.
The replay verifies the fixture bytes, native revision, observer digest, and observer source hashes.

The required native snapshot records the existing six experiments, including their initial and follow-up outcomes, application event counts, and retained frames.
The required peer check compares the initial trap and the two fresh invocations by outcome and application event count.
A report-only peer check retains the frame-count difference. After the initial trap the pinned runtime has one effect frame and KRS has zero effect scopes. Both fresh invocations have zero.
The direct interpreter query verifies the exact event sequence, empty scopes and application events, and the still-pending follow-up on the same source. [Direct guest witness](guest-state/README.md)
The same-Store entry refusals remain part of the native snapshot.
The [parent leaf](../README.md) retains its `9a13dc8` observer and lock.

Run from `semantics/starstream-krs` with the configured `KRS`.

```sh
leaf=integration/kink/host-failure/target-pin
bun "$leaf/build-native.ts"
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --locked --jobs 1
```

Set `STARSTREAM_TARGET_HOST_FAILURE_ORACLE` to reuse an observer built at the same pin.
The executable needs an adjacent `.provenance.json` containing `native_pin`, `observer_sha256` and `source_hashes`, as emitted by the builder.
