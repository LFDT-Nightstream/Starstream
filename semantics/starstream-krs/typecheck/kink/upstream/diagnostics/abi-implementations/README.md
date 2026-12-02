# UTXO ABI implementation signatures

The checker uses the typed declaration and typed method bodies to check ABI conformance. It consumes declarations by method name as it checks the implementation in source order. Missing or unexpected methods, parameter count, parameter type, and result type have their own diagnostic families. Parameter names do not affect conformance. Events have a separate declaration role.

The required comparison includes the exact original inputs for too few and too many implementation parameters. Controls exercise compatible renamed parameters, type and result mismatch, missing and extra methods, diagnostic order, and an ABI containing an event. The comparison covers diagnostic families. Native diagnostic labels and spans are a separate observation.

Run from `semantics/starstream-krs` with the native oracle built and `KRS` set.

```sh
bun progress.ts run typecheck typecheck/kink/upstream/diagnostics/abi-implementations compare --locked --jobs 2
```
