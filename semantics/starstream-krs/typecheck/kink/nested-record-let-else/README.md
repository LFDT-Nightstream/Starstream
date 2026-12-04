# Nested record and integer field let-else diagnostics

The required comparison uses the same authored source bytes in the checked KRS module graph and the native checker at Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.
It compares native diagnostic codes with the checker’s ordered module, code, and severity projection.
The equal-shape case confirms that matching a nested ordinary record uses structural equality even when the pattern spells a different record name.

| Control | Pinned outcome |
| --- | --- |
| Same-shape nested record under a different name | Admission |
| Existing plain record binding without a fallback | Admission |
| Integer literal against a Boolean field and unequal nested record shape | E0008 |
| Unknown nested record name or namespace | E0016 or E0017 |
| Unknown or missing nested field | E0018 or E0020 |
| Reusing one binding name in two nested fields | E0002 |
| Radix literal too large for a `u8` field | E0044 |
| Nondiverging fallback with a mismatched nested pattern | E0058 |

Set `STARSTREAM_MODULE_CHECK_ORACLE` to the frozen module checker attested by the native completion census.
The adapter checks its SHA-256 before observing the fixture.

```sh
"$KRS" kink compare --corpus typecheck/kink/nested-record-let-else --jobs 2 --locked
```

The [guest corpus](../../../interpret/kink/nested-record-let-else/README.md) compares actual successful and fallback exits.
