# Match arms with closed prelude tuple payloads

A declared subject can supply a closed payload layout to a nested product pattern.
The primary control directly matches `Result<(Option<bool>, bool), Inner>`.
Its successful `Ok` patterns cover the two nested `Option` tags.
Its `Err` pattern binds an ordinary record field.
The comparison also checks a parenthesized subject, a helper call with a closed return layout, a binding inside `Some`, and a match whose other outer arm binds no record.

The refusal controls cover missing and redundant coverage, constructor lookup, a mismatched nested sum, positional arity and tuple shape.
The compound wrong-outer-type control includes an unknown nested constructor and checks that the wrong subject diagnostic takes precedence.
Three existing prelude binding inputs are retained as fallback regression controls.

The peers compare ordered diagnostic module, code and severity.
An accepted KRS result must publish a typed module graph with no diagnostics.
This comparison concerns checked source. It does not execute the guest or compare complete diagnostics.
The helper control relies on the closed structural layout of the callable result. Callable results currently erase named record provenance, so an equivalent helper result with a named record pattern remains a separate coverage boundary.

The native input pin is `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.
`observe.ts` verifies the pinned module-check binary digest and the exact fixture bytes supplied by KINK.

From `semantics/starstream-krs`, using the workspace's pinned KRS binary and frozen module checker:

```sh
leaf=typecheck/kink/match-prelude-closed-payload
export STARSTREAM_MODULE_CHECK_ORACLE=/path/to/frozen/module-check
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
```
