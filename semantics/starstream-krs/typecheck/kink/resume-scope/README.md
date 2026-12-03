# Saved UTXO continuation

A UTXO constructor starts execution and saves its continuation when it yields. A unit method called on a suspended UTXO can use `resume` to continue that execution. The checked source rejects `resume` in a constructor with `resume-outside-method` and publishes the legal unit method with a checked resume instruction. [Language specification](../../../../../docs/language-spec.md#utxo-methods-and-coroutine-lifetimes) · [Checker queries](kink.lock)

The valid source creates a counter and calls `advance` through the ordinary checked guest export. The same instance yields first with `count = 1`, resumes, and yields again with `count = 3`. The guest query checks both suspensions, the method dispatch, and the final storage. The scoped Wasmtime test on the exact pinned revision observed the same second yield and storage values. [Valid source](../../../interpret/kink/fixtures/execution/resume-with-storage.star) · [Guest query](../../../interpret/kink/resume-scope/kink.lock)

Native revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a` accepts the constructor reproducer at typechecking and fails component validation when the current function requires an `i32` result and the tail callee returns no value. The native defect remains recorded at the component boundary. [Original source](../../diagnostics-kink/cases/component/resume-in-constructor.star) · [Native diagnostic](../../diagnostics-kink/snapshots/diagnostics/component/resume-in-constructor.json)
The checker flow routes the same source to the native adapter for a locked diagnostic snapshot and to the standalone KRS checker for its independent rejection query. [Paired evidence lock](kink.lock)

From the Starstream KRS workspace, run the checked source and guest witnesses.

```sh
bun interpret/kink/resume-scope/generate.ts
"$KRS" kink compare --corpus typecheck/kink/resume-scope --locked
"$KRS" kink query --package starstream-typecheck --definition main --corpus typecheck/kink/resume-scope --locked
"$KRS" kink query --package starstream-interpret --definition run --corpus interpret/kink/resume-scope --locked
```

To reproduce the native observations, copy `native-pinned.rs` to `starstream-runtime/tests/krs_resume_scope.rs` in the exact pinned checkout and set `STARSTREAM_RESUME_SCOPE_FIXTURES` to this workspace's `semantics/starstream-krs` directory.

```sh
cargo test --locked --release -p starstream-runtime --test krs_resume_scope -- --nocapture
```
