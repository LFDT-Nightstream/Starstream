# Continued conditional guest results

The checked graph and frozen Core Wasmtime invoke the same `select(i64)` export.
Both return 41 when the branch returns early and 17 when execution reaches the continuation.
The projection compares the exact source digest, argument and result using the shared i64 Core observer.

Set `STARSTREAM_CORE_I64_ORACLE` to the Core observer built with the [frozen native recipe](../overflow/original-bitwise/build-native.ts).
