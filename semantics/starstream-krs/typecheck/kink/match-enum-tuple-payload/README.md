# Anonymous tuple payloads in enum match arms

This comparison checks the same authored sources with KRS and the frozen Starstream module checker at `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.
It observes ordered diagnostic codes, severities, and module identities.

Each row covers its outer tag and its product-field tests.
True and false exhaust one Boolean field, and tests on separate fields retain their correlation.
A later row is useful when it reaches any value left by the previous rows.
Matching decimal and radix literals denote the same integer value.
The frozen checker treats integral axes as open, including the [separate 256-value u8 witness](known-boundaries/README.md).

Pattern and body typing precede exhaustiveness and redundancy.
Coverage errors E0027 and E0028 precede deferred integer-range validation.
The [guest comparison](../../../interpret/kink/match-enum-tuple-payload/README.md) observes source ordering and subject evaluation.

Set `STARSTREAM_MODULE_CHECK_ORACLE` to the frozen completion census module checker.
The adapter verifies its executable SHA-256.

```sh
"$KRS" kink compare --corpus typecheck/kink/match-enum-tuple-payload --jobs 1 --locked
```
