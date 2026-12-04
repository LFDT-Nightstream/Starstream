# Boolean tuple let-else guest results

Seven authored calls use the exact source fixtures in the [Boolean tuple checker corpus](../../../typecheck/kink/boolean-tuple-let-else/README.md).
The KRS observer loads each source through the ordinary checked module graph and invokes the linked `select(i64)` guest export.
The native peer invokes the same export through Core Wasmtime with an i64 argument at Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.
The projection compares the source digest, argument and completed i64 result.

Both Boolean tuples return 42 on success and 0 on fallback.
The irrefutable tuple returns 42 or 2 from its continuation.
The shadowing success case returns 42. [Separate fallback snapshots](shadow/README.md)

Run from `semantics/starstream-krs`. Use the existing Core observer built from the frozen archive.

```sh
leaf=interpret/kink/boolean-tuple-let-else
export STARSTREAM_TUPLE_CORE_ORACLE=/absolute/path/to/pinned/core-observer
bun interpret/kink/overflow/original-bitwise/build-native.ts "$frozen_native_workspace" "$STARSTREAM_TUPLE_CORE_ORACLE"
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
```
