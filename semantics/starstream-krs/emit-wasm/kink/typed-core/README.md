# Typed Core Wasm from checked Starstream

The required peers compare execution of the original `add.star` export against
the native compiler at `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`, using
identical source and arguments. The cases exercise an ordinary result and both
signed overflow boundaries with overflow checks enabled.

The emitter supplies a typed Core Wasm module to two peers. The binary peer
serializes it and executes the bytes in Bun WebAssembly. The semantic peer
passes the same module as a typed term to `wasm-krs:main`, followed by a typed
Wasm invocation. The native peer uses the pinned `--checked-integer` compiler
and Wasmtime observer.
A fourth peer invokes the original checked graph directly in `starstream-interpret:run` with the same exact i64 arguments.
The interpreter is compared separately with each emitted execution route. Each emitted route is also compared with the native peer.

The shared observation is a signed i64 return value or a checked integer trap.
The interpreter reports `guest_outcome = Trapped(integer-trap)` in a finished KRS run, while Wasm semantics stops with `Trapped(unreachable)` and Bun's binary runtime throws an unreachable trap.
The projection checks the corresponding terminal outcomes for these overflow inputs.

From `semantics/starstream-krs`, set `STARSTREAM_NATIVE_LEDGER_ORACLE`
to a pinned oracle that implements `--checked-integer`. The binary peer uses
the `wasm-tools` executable, which may be set through `WASM_TOOLS`.

```sh
"$KRS" kink emit --corpus emit-wasm/kink/typed-core
"$KRS" kink compare --package starstream-diagnostic-input --definition main \
  --corpus emit-wasm/kink/typed-core --jobs 2 --locked
```
