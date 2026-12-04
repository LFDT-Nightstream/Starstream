# Anonymous tuple patterns in positional enum payloads

The checker compares the source fixtures with the frozen Starstream module checker at `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.
It observes diagnostic codes, severities, and module identities in order.

| Boundary | Frozen result |
| --- | --- |
| Diverging fallback, fixed positional constructor, and valid nested tuple shape | Admitted |
| Nondiverging fallback with wrong constructor arity and subject type | E0058 |
| Wrong positional constructor arity with either subject type | E0024 |
| Wrong subject type with bad nested shape or repeated binding | E0025 |
| Wrong nested tuple shape with a valid subject | E0056 |
| Repeated binding with a valid subject | E0002 |
| Earlier wrong literal type followed by a bad tuple shape | E0008 |
| Earlier bad tuple shape followed by a wrong literal type | E0056 |
| Fallback refers to a binding introduced by the pattern | E0001 |
| Fallback refers to an existing parameter | Admitted |
| Plain binder for a prelude Option or Result variant | Admitted |

The [guest comparison](../../../interpret/kink/positional-enum-tuple-payload/README.md) exercises selected tag and payload checks.
Inferred prelude payload products, patterns without a fallback, and match coverage remain separate scopes.

From `semantics/starstream-krs`, set `STARSTREAM_MODULE_CHECK_ORACLE` to the completion census module checker.
The observer verifies the executable SHA-256.

```sh
"$KRS" kink compare --corpus typecheck/kink/positional-enum-tuple-payload --jobs 1 --locked
```
