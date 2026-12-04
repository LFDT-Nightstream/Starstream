# Sibling pattern diagnostic order

Both peers check the same authored source through their module checkers.
The required comparison projects ordered module, diagnostic code, and severity against Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.

| Control | Pinned outcome |
| --- | --- |
| Mistyped literal before malformed shape in another named enum field | E0008 |
| Same fields in reverse pattern order | E0056 |
| Mistyped literal before a missing record field | E0008 |
| Mistyped literal in an ordinary record before a malformed enclosing tuple sibling | E0008 |
| Mistyped literal in a nested tuple before a malformed sibling | E0008 |
| Malformed first tuple sibling before a mistyped literal | E0056 |
| Out-of-range radix literal followed by malformed tuple shape | E0056 |
| Out-of-range radix literal with the rest of the shape valid | E0044 |
| Nondiverging fallback and two erroneous payload fields | E0058 |

A structural pattern failure keeps the already visited fields' type constraints.
The checker collects those constraints in source order after the earlier initializer, fallback and subject checks.
The retained steps carry type obligations without initializing runtime locals.
Literal magnitude is checked in the later validation phase after successful structural and type checking.

From `semantics/starstream-krs`, set `STARSTREAM_MODULE_CHECK_ORACLE` to the frozen module checker attested by the native completion census.
The observer verifies the executable SHA-256 before checking each fixture.

```sh
"$KRS" kink compare --corpus typecheck/kink/sibling-pattern-order --jobs 1 --locked
```
