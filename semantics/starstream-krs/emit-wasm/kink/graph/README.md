# Checked module graph emission

The emitter selects one declared contract entry and links its reachable helper modules into one component.
Named calls use the checked module and declaration identities. A `script fn` can be exported from a reachable helper module. Plain functions are private to the component.

KINK feeds the same checked artifact to the interpreter and emitter.
The native adapter compiles the original multi-file source with Starstream, then invokes the selected export with Wasmtime.
The cases cover a helper script called from the entry, a direct export from a helper module, and an importer-relative path from a nested source file.

Separately emitted contracts need the callee component digest in the caller’s `external-id` annotation.
The current local `wasm-tools` 1.244.0 rejects WIT `@external-id` attributes.
A local packaging probe using the native compiler’s `wit-parser` and `wit-component` 0.263.0 retained the attribute through metadata embedding, component encoding, and interface decoding.

Run from `semantics/starstream-krs` after building `starstream-native-oracle` with the `native-oracle` feature.

```sh
KRS="$KRS" bun interpret/kink/graph/exports/generate.ts
KRS="$KRS" "$KRS" kink compare --corpus emit-wasm/kink/graph --locked --output text
KRS="$KRS" bun emit-wasm/build.ts --workspace ../../starstream-to-wasm/tests/multifile/helper_script_exported --entry main.star -o /tmp/helper.wasm
wasmtime run --invoke 'helper-script()' /tmp/helper.wasm
```
