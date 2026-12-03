# Typed Core Wasm locals

The native `starstream-to-wasm/tests/inputs/integer_radix.star` fixture is reused byte for byte from Starstream at `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
It invokes `main` with no arguments and returns i64 `288`, as in the existing execution corpus.
The authored `parameter_offset.star` control invokes `shifted(39)` and returns i64 `42`. Its first local follows the i64 parameter, and a second local copies the first as a u8.

The two fixtures compare the checked Starstream interpreter, the emitted typed module in `wasm-krs:main`, the emitted module serialized to binary and executed in Bun WebAssembly, and the pinned native component in Wasmtime.
The [direct lowering corpus](../core-hill-climb/README.md) checks the emitted slot indices and carriers, including the radix fixture's dead u8 and u16 values.
The pinned native Core snapshot omits those unused local bindings.

Run from `semantics/starstream-krs` with configured KRS, the pinned native component observer in `STARSTREAM_NATIVE_ORACLE`, and `wasm-tools` available.

```sh
"$KRS" kink emit --corpus emit-wasm/kink/typed-locals
"$KRS" kink compare --package starstream-diagnostic-input --definition main \
  --corpus emit-wasm/kink/typed-locals --jobs 2 --locked
```
