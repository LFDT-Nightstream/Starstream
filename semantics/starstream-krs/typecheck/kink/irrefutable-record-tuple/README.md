# Record tuple bindings without a fallback

The required comparison checks the same authored source through the KRS module graph and the frozen native checker at Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.
It compares ordered module, code, and severity.

| Control | Native outcome |
| --- | --- |
| Tuple field with a name and wildcard | Admission |
| Boolean literal or well-typed radix literal in a tuple field | E0057 |
| Radix literal outside the declared integer range | E0057 |
| Boolean test with an integer field | E0008 |
| Non-tuple field or wrong tuple arity | E0056 |
| Repeated binding across tuple and record siblings | E0002 |

The checker resolves and validates the product before deciding whether a fallback is needed.
The pinned compiler reports refutability before checking the magnitude of a typed integer literal.
The [guest corpus](../../../interpret/kink/irrefutable-record-tuple/README.md) observes the admitted binding through guest execution.

From `semantics/starstream-krs`, set `STARSTREAM_MODULE_CHECK_ORACLE` to the frozen module checker attested by the native completion census.
The adapter verifies its SHA-256 before the comparison.

```sh
"$KRS" kink compare --corpus typecheck/kink/irrefutable-record-tuple --jobs 1 --locked
```
