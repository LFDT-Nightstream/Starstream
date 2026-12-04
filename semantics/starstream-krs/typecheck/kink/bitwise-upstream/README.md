# Original bitwise checker outcomes

This corpus stages the same eleven byte-exact programs used by the [syntax corpus](../../../syntax/kink/bitwise-upstream/README.md).
The two peers compare checked admission and the first entry diagnostic code.
Accepted cases publish a checked module graph, including the compact nested generic with a right shift.
The three Boolean bitwise cases and two mixed-width shift cases report `E0006`.
The syntax corpus establishes native parse acceptance independently. [Source and selector provenance](../../../syntax/kink/bitwise-upstream/SOURCES.toml)

Use the existing native module-check observer built against `583a8b2511f3ada84e9d10e2977b357e8bbc468a` and set `STARSTREAM_MODULE_CHECK_ORACLE`.
Run from `semantics/starstream-krs` with `KRS` configured.

```sh
leaf=typecheck/kink/bitwise-upstream
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --locked --jobs 2
```
