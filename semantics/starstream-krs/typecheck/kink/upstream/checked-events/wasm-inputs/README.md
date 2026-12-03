# Checked event operations in original Wasm fixtures

This corpus compiles the original `events.star`, `utxo_main_fn.star`, and `utxo_fn.star` sources with both checkers.
The observation includes checked event declarations and their parameter order and types, routine roles, emit targets, typed integer arguments, and resolved ordinary calls.
The source inputs are checked against the pinned repository revision.
The native checker runs each file as one source module, whose fixture filename supplies the common module identity.
Each observer resolves event and call targets against its own checked declarations before comparing source-level identities.

The corpus covers direct script, embedded test, UTXO constructor, and private method emission.
It also checks the embedded test's call to a script and the UTXO constructor's call to its own private method.
Comparison stops at the checked artifact.

From `semantics/starstream-krs`, build and compare with the pinned observer.

```sh
leaf=typecheck/kink/upstream/checked-events/wasm-inputs
bun typecheck/kink/upstream/checked-facts/build-native.ts "$leaf/native.rs" "$leaf/.native-oracle"
"$KRS" kink emit --corpus "$leaf"
KRS="$KRS" "$KRS" kink compare --corpus "$leaf" --locked
```
