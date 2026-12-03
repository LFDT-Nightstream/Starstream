# Record-valued returns

The checked artifact gives record results an explicit ordered field list. The witness uses the exact upstream `Point` declaration in a helper's qualified return annotation. Its caller reads `point.y` from the returned value. The interpreter and native Wasmtime both return `29`.
[Source fixture](../qualified-annotations/fixtures/known-qualified-result.star) · [Artifact assertion](generate.ts) · [Comparison and query lock](kink.lock)

This witness crosses a guest helper call. It exercises record fields that the checker already supports as stored values. Resource and host ABI result behavior have separate coverage.
The existing tuple-boundary fixture checks that the return type and value keep their ordered member representation. Both runtimes produce the tuple `(true, 200)`.

From the Starstream KRS workspace after building the native oracle and configuring KRS:

```sh
KRS="$KRS" bun typecheck/kink/name-resolution/record-returns/generate.ts
KRS="$KRS" "$KRS" kink compare --corpus typecheck/kink/name-resolution/record-returns --locked
"$KRS" kink query --corpus typecheck/kink/name-resolution/record-returns --locked
```
