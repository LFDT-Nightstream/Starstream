# Anonymous tuple patterns in record let-else

Both peers check the same authored source through the ordinary module graph.
The required check compares ordered module, code, and severity with the module checker pinned at Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.

| Control | Pinned outcome |
| --- | --- |
| The record field has a scalar type or the wrong tuple arity | E0056 |
| A Boolean tuple element tests an integer field | E0008 |
| The tuple and another record field bind the same local | E0002 |
| The field has the wrong shape and the fallback can continue | E0058 |

The field types supply the positional tuple shape.
The fallback is checked in the original lexical scope before validating the tuple shape and its children.
The [guest corpus](../../../interpret/kink/record-tuple-let-else/README.md) exercises successful, mutable, and refutable nested bindings.

From `semantics/starstream-krs`, set `STARSTREAM_MODULE_CHECK_ORACLE` to the frozen module checker attested by the native completion census.

```sh
"$KRS" kink compare --corpus typecheck/kink/record-tuple-let-else --jobs 1 --locked
```
