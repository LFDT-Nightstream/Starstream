# UTXO storage scope after ABI conformance failure

The invalid implementation fixture declares storage `sealed` inside `Holder` and then refers to it in a top-level helper.
The control supplies the ABI's required empty method and keeps every other source byte the same.
The generator checks that exact edit and passes the original fixture source through the canonical source graph loader.

| Case | Pinned native checker | KRS checked graph |
| --- | --- | --- |
| Failed implementation | E0048 for the omitted method | ABI conformance failure, followed by unbound `sealed` |
| Valid implementation | E0001 for unbound `sealed` | Unbound `sealed` |

The native snapshot comes from Starstream `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
Native `infer_utxo` pushes a lexical scope and inserts storage into it.
Its return through `check_abi_impl(...)?` on the omitted method bypasses `env.pop_scope()`.
The body loop in `process_definitions` continues to the helper with the failed UTXO's scope still active. [Pinned UTXO scope](../../../../../../../../starstream-compiler/src/typecheck/infer.rs#L1368), [pinned body loop](../../../../../../../../starstream-compiler/src/typecheck/infer.rs#L680)

The two bounded queries require terminal KRS graph rejection, the full ordered diagnostic lists and an empty checked graph.
The failed implementation uses a pinned native diagnostic snapshot.
The valid implementation compares the unbound-name rejection with native through the ordinary acceptance view.
Each query is restricted to its fixture's generated source graph.

From the language workspace, configure `KRS` and `STARSTREAM_NATIVE_ORACLE` for the pinned checker and run:

```sh
leaf=typecheck/kink/upstream/diagnostics/utxo-abi-recovery/scope-isolation
bun "$leaf/generate.ts"
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --locked
"$KRS" kink query --corpus "$leaf" --locked
```
