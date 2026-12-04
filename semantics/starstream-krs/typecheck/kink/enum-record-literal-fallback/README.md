# Enum record literal pattern diagnostics

Both peers check the same authored source with the ordinary module checker.
The required comparison projects ordered module, code, and severity against Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.

| Control | Pinned outcome |
| --- | --- |
| Integer literal against a Boolean payload field | E0008 |
| Integer literal out of range for a `u8` payload field | E0044 |
| Unknown or missing payload field | E0018 or E0020 |
| Nondiverging fallback paired with a mistyped payload test | E0058 |

The fallback is checked once in the scope before the pattern bindings.
Named payload literals use the existing product literal checks after fallback checking.
The [guest corpus](../../../interpret/kink/enum-record-literal-fallback/README.md) distinguishes passing the tag and payload tests from failures of either.

From `semantics/starstream-krs`, set `STARSTREAM_MODULE_CHECK_ORACLE` to the frozen module checker attested by the native completion census.
The observer checks the binary SHA-256 before observing source.

```sh
"$KRS" kink compare --corpus typecheck/kink/enum-record-literal-fallback --jobs 2 --locked
```
