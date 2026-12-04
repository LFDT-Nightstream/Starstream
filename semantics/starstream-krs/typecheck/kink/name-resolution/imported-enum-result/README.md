# Imported enum result declarations

Each entry imports a helper by alias or through its module namespace.
The provider's declared result names an enum containing `Point`.
Its return expression constructs a structurally equal enum whose payload names `Other`.
The canonical and foreign payload patterns distinguish the result declaration from the expression that produced the value.

The checker comparison observes typed graph admission and ordered diagnostics on exact provider and entry bytes.
The corpus covers named and positional enum payloads in plain and refutable bindings, foreign record names and missing fields.
The [native receipt](NATIVE-RECEIPT.json) records the frozen revision and checker executable hash.

Set `STARSTREAM_MODULE_CHECK_ORACLE` to the frozen checker and invoke the pinned KRS from `semantics/starstream-krs`.

```sh
"$KRS" kink compare --corpus typecheck/kink/name-resolution/imported-enum-result
```
