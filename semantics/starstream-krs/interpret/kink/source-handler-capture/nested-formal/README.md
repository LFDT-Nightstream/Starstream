# Nested handler argument capture

These two authored embedded tests isolate access to the enclosing handler's formal argument.
Both declare an outer `input` of 11 and an inner `inner_value` of 3.
The control changes only the inner result from `input + inner_value` to `inner_value`.
The parent corpus separately exercises a nested handler that combines an inherited capture with an enclosing formal. [Source-derived captures](../README.md)

The ordinary KRS source graph checker publishes an outer clause and an inner clause with one capture from the outer argument at slot 0.
The inner clause reads its own explicit argument at slot 0 and the captured value at slot 1.
The guest consumes the unchanged checked graph.
Its trace records only the explicit `Outer(11)` and `Inner(3)` arguments at raise and entry, records each handler result and the corresponding resume, closes both scopes, and emits `Log(14)` and `Log(11)` in order.

At pinned Starstream revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`, source checking accepts the same input and the component lowerer reports `unknown name input` at bytes 326–331.
The projection snapshots the lowering result separately from the guest query.
The control publishes two ordinary clauses and both KRS and pinned Wasmtime emit `Log(3)` then `Log(11)`.
Its end comparison uses the selected test's ordered scalar application events.
The KRS generator also checks handler effect identities, boundary arguments, results, scope closure and event ownership.

The pinned compiler source-checks the [mutable capture controls](../../../../typecheck/kink/upstream/diagnostics/handler-capture/README.md) and then fails to lower them.

| Source | First native lowering error | Mutation boundary under test |
| --- | --- | --- |
| `read-after-subject-mutation.star` | Unknown `count` at 221–226 | Read after protected subject writes to the enclosing binding |
| `assignment-unknown-name.star` | Unknown `count` at 140–145 | Write in the handler followed by enclosing read |
| `nested-captures.star` | Unknown `count` at 234–239 | Nested write to the enclosing binding using an outer handler argument |

KRS publishes shared places for these scalar captures. [The mutable place corpus](../live-places/README.md) independently exercises the resulting guest behavior.
Lifetime across UTXO suspension remains open.

Run from `semantics/starstream-krs` with `KRS` configured.
The native peers reuse the pinned checked-integer and embedded-test observers from the [binder corpus](../../handler-binders/README.md).
Their executables can be selected with `STARSTREAM_HANDLER_CODEGEN_ORACLE` and `STARSTREAM_HANDLER_RUNTIME_ORACLE`.

```sh
leaf=interpret/kink/source-handler-capture/nested-formal
bun "$leaf/generate.ts" --exercise
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --locked --jobs 1
"$KRS" kink query --corpus "$leaf" --full --no-explain --locked
```

Use `krs kink accept --corpus "$leaf" --projection nested-enclosing-formal-lowering` to refresh the native snapshot when deliberately changing its pinned reference.
