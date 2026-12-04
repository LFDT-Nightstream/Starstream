# Literal binding guest results

Both peers run `select(i64)` on the exact same source and inputs.
The first unit initializer increments the counter by one.
The second increments it by two and has a fallback that would return −90.
The final integer literal selects success or fallback.
Both peers return 43 on a match and −17 on a mismatch, observing both unit initializers exactly once on either path.

Set `STARSTREAM_CORE_I64_ORACLE` to the observer built using the [frozen Core recipe](../overflow/original-bitwise/build-native.ts).
