# Ordinary wildcard execution

Both peers call `select(i64)` on the same source.
The function adds one and two to the same counter in two discarded initializers.
It reads that counter through a name beginning with an underscore.
Inputs 0 and 4 return 3 and 7 in both peers.

Use the observer built by the [frozen Core recipe](../overflow/original-bitwise/build-native.ts).
