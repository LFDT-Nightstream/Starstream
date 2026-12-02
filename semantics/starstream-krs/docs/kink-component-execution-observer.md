# KINK feature request for executing emitted artifacts

Starstream's KRS Wasm definition finishes with core WebAssembly text and WIT.
Its native compiler produces a Wasm component through a different lowering pipeline.
Compare the exported interface and what the two components do when called with the same arguments.
The two compilers can use different instruction layouts and export wrapper bodies.

KINK can compare end cells and evaluate a typed view in another KRS definition through `observer`.
The Starstream case also needs to observe execution with Wasmtime.
At k-rust revision `69d19e5b4a`, the component harness uses the case manifest's source, compile mode, and actions, passes the KRS end to the Wasm tools, and compares the resulting calls with the native compiler and runtime. [Component comparison harness](../emit-wasm/kink/compare-execution.ts)

## Requested behavior

Allow an end projection to invoke a versioned external observer on selected typed end cells and the same case's inputs.
The observer should return typed observations for a normal result, a guest trap, or a failed observation.
For Starstream, it receives the emitted WAT and WIT plus the invocation arguments, then packages, validates, and executes the component.
The native implementation can continue to compile the same source and return the same observation schema through its existing adapter.

Include the observer identity, selected end values, and invocation inputs in the comparison cache and lock dependencies.
Preserve exact integer values across the request.
Keep invalid generated artifacts and observer failures distinct from a guest execution trap.
The raw codegen end remains available for debugging.

## Example comparison

Use the existing `overflow-i64-max-plus-one.star` case with overflow checks enabled.
The checked artifact contains the addition, the codegen end contains a valid module and WIT, and invoking the exported function traps.
The native compiler's component must trap on the same call.
An invalid WAT token is an observation failure and should leave the required comparison unsatisfied.
A valid emitted module that returns a wrapping result must produce a behavior difference.
