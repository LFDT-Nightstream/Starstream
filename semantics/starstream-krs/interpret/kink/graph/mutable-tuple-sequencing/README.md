# Mutable tuple sequencing

The terminal mutable tuple is the last statement in its embedded test.
Each initializer call emits one event, so completion requires evaluating both members even when there is no later use of the bindings.
The continuation case uses the same initializer, mutates the first bound field, and emits the sum from its two local bindings.
The final case controls for a direct return value used as an event argument.

| Test | Ordered scalar events |
| --- | --- |
| Terminal mutable tuple | `[12, 30]` |
| Mutable tuple with continuation | `[12, 30, 43]` |
| Direct return value | `[42]` |

The native observation comes from the pinned embedded-test observer at Starstream revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
KINK compares ordinary test completion and the actual ordered event payloads.
The KRS patterns also check their resolved event identity.

Run from `semantics/starstream-krs` with `KRS` configured.
The native executable is the same pinned embedded-test adapter used by the [handler binders](../../handler-binders/README.md).
Set `STARSTREAM_TUPLE_SEQUENCING_NATIVE_ORACLE` to select a different location for that pinned executable.

```sh
leaf=interpret/kink/graph/mutable-tuple-sequencing
bun "$leaf/generate.ts"
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --locked --jobs 1
"$KRS" kink query --corpus "$leaf" --full --no-explain --locked
```
