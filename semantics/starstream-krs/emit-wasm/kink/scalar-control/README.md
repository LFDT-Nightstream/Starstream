# Scalar control in emitted Wasm

The cases reuse checked artifacts and original source inputs from the [checked source execution corpus](../../../interpret/kink/source-execution/README.md).
KINK compares the interpreter, the native compiler and runtime, and components emitted from the shared checked artifact.
The projections observe completion, traps, and scalar values.
The emitter adapter loads the core module through Bun's WebAssembly API and checks that it carries component type metadata before executing the packaged component.

The cases exercise lazy Boolean expressions with trapping operands, conditional result selection, and a loop that updates an outer local while declaring a shadowed local in its body.

From the Starstream KRS workspace, set `KRS` to the configured executable and run:

```sh
bun interpret/kink/source-execution/generate.ts short-circuit short-circuit-else-if while-scope
"$KRS" kink compare --corpus emit-wasm/kink/scalar-control --locked --output text
```
