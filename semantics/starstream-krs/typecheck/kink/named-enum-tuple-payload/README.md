# Anonymous tuples in named enum payloads

The required comparison checks the same authored source with the KRS module graph and the native checker at Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.
It projects ordered module, diagnostic code, and severity.

| Control | Pinned outcome |
| --- | --- |
| Fixed named enum payload with an anonymous tuple pattern | Admission |
| Valid enum subject with a non-tuple field or wrong nested tuple arity | E0056 |
| Boolean tuple pattern against an integer member | E0008 |
| Radix literal exceeds the declared u8 member range | E0044 |
| Wrong named enum subject, including with bad arity or unknown or missing field | E0008 |
| Nondiverging fallback with wrong subject and bad tuple arity | E0058 |
| Existing positional constructor with wrong subject and repeated name | E0025 |

For a named variant binding the checker validates the initializer, then the lexical fallback, then the selected enum subject before checking the payload field shape and element types.
The [guest corpus](../../../interpret/kink/named-enum-tuple-payload/README.md) observes the matching and failed exits.

The original [two-failure fixture](../sibling-pattern-order/fixtures/literal-before-shape.star) exposed a diagnostic-order mismatch.
With a valid initializer and fallback, the native checker reported E0008 for the Boolean literal in the first tuple, and the earlier KRS model reported E0056 for attempting to destructure the later i64 field as a tuple.
The sibling-order checker and mutation comparisons now preserve that exact source and its ordering controls. [Sibling-order corpus](../sibling-pattern-order/README.md)

From `semantics/starstream-krs`, set `STARSTREAM_MODULE_CHECK_ORACLE` to the frozen module checker attested by the native completion census.
The adapter verifies the exact executable SHA-256.

```sh
"$KRS" kink compare --corpus typecheck/kink/named-enum-tuple-payload --jobs 1 --locked
```
