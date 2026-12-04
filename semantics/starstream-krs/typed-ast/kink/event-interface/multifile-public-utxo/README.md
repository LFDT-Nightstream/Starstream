# Original multifile event interface

This leaf reuses both source files from the [original public UTXO workspace](../../../../../../starstream-to-wasm/tests/multifile/public_utxo) at Starstream `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
Both peers verify the input bytes against the pinned Git blobs.

The checked observer reads the resolved event declaration and its ordered parameters from the checked entry.
It uses the shared `event-interface` naming projection for the ABI and event names.
The native observer builds the original component and reads the actual event imports and component function signatures from Wasmtime's component type.
The projection compares the qualified interface and function names, ordered parameter labels and scalar types, and result type.
The original workspace exposes `starstream:events/observations`, with `value(value: s64)` returning unit.

The [original snapshot](../../../../../../starstream-to-wasm/tests/snapshots/multifile@public_utxo.snap) also records the coordinator, resource interface, and embedded test.
This leaf covers the logical event import and its signature.
The [guest corpus](../../../../interpret/kink/graph/qualified-utxo/README.md) covers the event emitted by the original test.

Run from `semantics/starstream-krs` with `KRS` configured and the prepared native source archive available.
The builder verifies the pinned source crates and reuses the native snapshot target.

```sh
leaf=typed-ast/kink/event-interface/multifile-public-utxo
bun "$leaf/build-native.ts" "$STARSTREAM_PINNED_REPO"
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 1 --locked
```

Set `STARSTREAM_NATIVE_MULTIFILE_EVENT_ORACLE` to reuse a built reference executable with the adjacent `.provenance.json` emitted by the builder.
