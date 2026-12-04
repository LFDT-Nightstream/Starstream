# Enum tuple payload bindings in the guest

The same authored source runs through the frozen compiler and Wasmtime and through the KRS checked graph and guest.
The positional case binds a public mutable scalar through an annotated nested tuple and unit pattern, increments it, and emits 42.
The named case binds a scalar through the same nested product shape and emits 43.

From `semantics/starstream-krs`, set `STARSTREAM_IRREFUTABLE_ENUM_TUPLE_GUEST_NATIVE` to the frozen disclosure observer directory.
The adapter verifies its provenance.

```sh
leaf=interpret/kink/irrefutable-enum-tuple-payload
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 1 --locked
```
