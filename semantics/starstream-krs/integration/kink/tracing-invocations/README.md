# Effect rejection at the tracing boundary

The `proving/effect-after-handler-scope` case invokes the same coordination script used by the native test `effect_raised_after_its_scope_is_popped_is_unhandled`. [Native test](../../../../../starstream-proving-runtime/tests/runtime_e2e.rs)

The native observer feeds the fixture bytes and export name to `trace_coordination_script` from the proving-runtime test harness.
That harness registers and enables Neo-Wasm tracing before it invokes the component export.
The invocation fails with `effect not handled: foo::hello[]`. The error leaves the harness before it decodes per-instance traces or interleaves a transaction.
The native snapshot records the inner cause and the lack of a completed transaction trace. [Native snapshot](snapshots/native-failure-cause/proving/effect-after-handler-scope.json)

The KRS observer checks the fixture as a module graph and invokes the selected export through the canonical interpreter.
It requires the guest's trapped outcome and the trace bridge's terminal trap event to agree on the failure kind.
The trace bridge stops at the trap before completing a transaction trace.
The required peer check compares the failure kind and whether a completed transaction trace exists.
The report-only rows compare each observer with the fixture transport's empty observation cells. [KINK flow](FLOW.toml)

Per-instance effect event equality, transaction replay, and proof verification require separate evidence.
The separate guest effect corpus compares embedded execution through the guest layer. [Guest effect corpus](../../../interpret/kink/effects/FLOW.toml)

Run the scoped native assertion from the repository root:

```sh
cargo test --offline --locked --release -p starstream-proving-runtime --test runtime_e2e \
  effect_raised_after_its_scope_is_popped_is_unhandled -- --exact
```

From the Starstream KRS workspace:

```sh
cargo build --offline --locked --manifest-path integration/kink/handoffs/native-ledger-oracle/Cargo.toml
bun progress.ts run integration integration/kink/tracing-invocations compare --locked
```
