# Declared enum columns inside prelude tuple arguments

A closed prelude argument can be a tuple with a source-declared enum member.
The complete and missing-row inputs exercise the actual `ChoiceBit` tag column inside `Result<(ChoiceBit, bool), Inner>`.
The compatible alternate enum and reversed constructor order exercise structural compatibility while using the declared subject's ordered column for coverage.
The neighboring inputs cover closed structural prelude tuples, a helper result, direct named prelude payloads, and existing annotated and inferred variant fallback behavior.

Each check compares the actual frozen and KRS module diagnostics as ordered module, code and severity.
Accepted KRS inputs publish a checked module graph with no diagnostics.
The observer verifies the frozen 583a8b25 binary and the exact input bytes.

From `semantics/starstream-krs`:

```sh
leaf=typecheck/kink/match-prelude-nominal-payload
export STARSTREAM_MODULE_CHECK_ORACLE=/path/to/frozen/module-check
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
```
