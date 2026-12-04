# UTF-8 values in quoted source declarations

Two fixtures exercise the decoded value of a quoted import path and a named test description with Unicode, escaped quotes and backslashes, and tab, CR and LF escapes.
The peers read the declared value from the frozen native AST and the ordinary KRS source parser output.
The comparison projects the full UTF-8 bytes as hex for KINK's ASCII trusted value codec.

From `semantics/starstream-krs`, set `STARSTREAM_TARGET_PARSER_ORACLE` to the completion-pin native AST observer and its adjacent provenance file.

```sh
leaf=syntax/kink/quoted-line-endings/utf8
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
```
