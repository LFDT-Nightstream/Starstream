# Constructor let-else fallbacks that yield

Both peers check the same authored source through their module checkers.
The required comparison projects the ordered diagnostic module, code, and severity against Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.

| Source | Control | Pinned outcome |
| --- | --- | --- |
| `scalar-yield-return.star` | The fallback yields and returns after resumption. | Admission |
| `scalar-yield-only.star` | The fallback yields and can reach its end after resumption. | E0058 |
| `record-two-yields-return.star` | A record fallback suspends twice and returns. | Admission |
| `record-yield-fallthrough.star` | A record fallback yields and emits an event before reaching its end. | E0058 |
| `enum-record-yield-return.star` | The exact enum-record payload miss falls back to a suspension, an event and a return. | Admission |

The KRS observer additionally counts the typed constructor yield nodes in each admitted graph.
The scalar and enum-record constructors each have two source yield sites.
The two-yield record fallback has three total sites including the successful path.
A yield suspends the constructor and preserves its continuation.
The divergence check follows that continuation to decide whether the fallback can complete normally.

The frozen native scalar-event executable observer fails to lower the exact enum-record source with `TODO: Component ABI for function with too many params`.
The source on that boundary remains admitted by the pinned checker.
The test corpus compares checker outcomes and KRS checked constructor structure.

An independent KRS guest run of the enum fixture suspends the new handle, resumes it through `Holder::next`, emits `Value(-31)`, retires the handle, and completes the test.

From `semantics/starstream-krs`, set `STARSTREAM_MODULE_CHECK_ORACLE` to the module checker attested by the frozen native completion census.
The adapter verifies its SHA-256 before comparison.

```sh
leaf=typecheck/kink/constructor-fallback-yield
"$KRS" kink compare --corpus "$leaf" --jobs 1 --locked
```

To reproduce the separate pinned lowering observation, set `STARSTREAM_PINNED_DISCLOSURE_NATIVE` to the scalar-event observer directory built by [disclosure-execution](../../../interpret/kink/disclosure-execution/README.md).

```sh
"$STARSTREAM_PINNED_DISCLOSURE_NATIVE/observe-disclosure" \
  typecheck/kink/constructor-fallback-yield/fixtures/enum-record-yield-return.star \
  test 'Enum record fallback has one yield site'
```
