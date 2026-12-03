# Runtime calls with arguments

The checker resolves the aliased WIT name against the embedding-supplied function signature.
The checked expression carries the resolved function and ordered typed arguments.
The interpreter evaluates the two nested reads left to right before requesting the outer call, and preserves the exact integer past JavaScript's safe range.

The fixture catalog defines a test host under `example:fixture/host`. These queries check the KRS request and reply boundary with that host. The [diagnostic comparison](../../../typecheck/diagnostics-kink/parity/FLOW.toml) pairs native and KRS errors for runtime calls on ordinary functions and for excess arguments to Cardano imports.

From the Starstream KRS workspace, with `KRS` configured:

```sh
bun interpret/kink/runtime-arguments/generate.ts
bun progress.ts run interpret interpret/kink/runtime-arguments query --locked
```
