# Integer tuple let-else guest results

Eight authored calls share four exact source files with the [integer tuple checker corpus](../../../typecheck/kink/integer-tuple-let-else/README.md).
The KRS observer elaborates the source through the checked module graph and runs the linked `select` export.
The native peer compiles the same source and invokes the Core Wasmtime export using i64 carriers at Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.
The peer projection and lock record the source SHA-256, the ordered arguments and the completed i64 result.

| Fixture | Arguments | Result |
| --- | --- | --- |
| `integer-tuple-let-else.star` | `[7]` | `42` |
| `integer-tuple-let-else.star` | `[6]` | `0` |
| `integer-tuple-radix.star` | `[7]` | `42` |
| `integer-tuple-radix.star` | `[6]` | `0` |
| `integer-tuple-narrow-width.star` | `[42]` | `42` |
| `tuple-independent-integer-boolean.star` | `[7, 1]` | `42` |
| `tuple-independent-integer-boolean.star` | `[7, 0]` | `0` |
| `tuple-independent-integer-boolean.star` | `[6, 1]` | `0` |

Run from `semantics/starstream-krs` using the same [pinned Core observer](../boolean-tuple-let-else/README.md) as the Boolean tuple corpus.

```sh
leaf=interpret/kink/integer-tuple-let-else
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
```
