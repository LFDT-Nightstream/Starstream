# Outer Option and Result record bindings

The three plain bindings check E0057 when a constructor pattern fails to cover the other prelude tag.
The two unannotated let-else bindings and the explicitly annotated Option let-else binding admit.
The Option guest selects the exact embedded test and emits `[41, -1]` for a Some record field and the None fallback.

The peer comparison uses the ordinary checked graph and the interpreter, alongside the same-source frozen checker and Wasmtime observers.
The [receipt](NATIVE-RECEIPT.json) binds the source and observer hashes.
Run with the environment described in the [parent checker corpus](../README.md).

```sh
leaf=typecheck/kink/name-resolution/outer-prelude-record-match/binding
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
```
