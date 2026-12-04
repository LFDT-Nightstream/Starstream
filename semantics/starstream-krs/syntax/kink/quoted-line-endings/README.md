# Line endings inside quoted source strings

The frozen native parser decodes raw LF, CRLF and CR inside quoted test descriptions and import paths.
All eight raw inputs have an escaped twin with the same full normalized native AST.
The decoded bytes retain LF as `0a`, CRLF as `0d0a` and CR as `0d`.
The comparison uses the source strings as decoded from the TOML manifest, including literal CR and LF at their original byte positions.
Provenance records each raw and escaped source byte string and the resulting decoded value.

The locked comparison agrees on all 25 admission decisions and 18 normalized ASTs.
Both parsers reject the five malformed inputs, a test-description `\f` escape and an import-path `\u0041` escape.
The eight native snapshots retain their original contents.
The [UTF-8 comparison](utf8/README.md) also checks two decoded strings containing Unicode and all five escapes.

The native test and import productions call `primitives::string_literal`, which accepts five escapes and literal line endings.
KRS recognizes both fields with the Starstream quoted-source token.
The token retains its original spelling for source locations, and the same typed decoder supplies the normalized import and test declarations. [Import cases](../imports/README.md)

This comparison stops at the parsed declaration and decoded value.
Import target resolution belongs to the module graph.

From `semantics/starstream-krs`, set `STARSTREAM_NATIVE_AST_ORACLE` to the AST observer built from the frozen compiler and the recorded projection.

```sh
"$KRS" kink emit --corpus syntax/kink/quoted-line-endings
"$KRS" kink compare --jobs 2 --locked --corpus syntax/kink/quoted-line-endings
```
