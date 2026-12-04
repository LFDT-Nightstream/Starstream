# Leading underscore in structured patterns

The source grammar treats the bare pattern `_` as a wildcard.
The identifier grammar also admits `_` as a complete component of a scoped name or the name of a record pattern.
[Language grammar](../../../../../../docs/language-spec.md#grammar)

At the frozen Starstream pin, the native parser chooses the wildcard before the structured and scoped alternatives.
Its guard tests whether an identifier can start after the underscore.
In a pattern starting `_::Empty` or `_ { value }`, the wildcard consumes `_` and the enclosing production rejects the following punctuation.
This is the same early wildcard rule seen in the underscore-digit cohort.
[Native pattern grammar](../../../../../../starstream-compiler/src/parser/pattern.rs) · [Underscore-digit evidence](../underscore-digit-pattern/README.md)

The four authored cases replay the exact frozen rejection for a match arm, a record pattern, a let-else binding, and a nested handler payload.
Separate typed KRS patterns check the qualified and record nodes at those positions.
The grouped match subjects keep the comparison at the pattern boundary.
[Refusal snapshots](snapshots/native-pattern-refusal) · [Typed patterns](PATTERNS.toml)

The locked agreement domain covers a qualified expression beginning with `_`, a regular qualifier, a variant named `_`, and the bare wildcard.
The malformed qualifier is recorded separately in the direct preflight because KRS refuses the program while parsing it for KINK.
[Cases and domains](FLOW.toml) · [Exact provenance](PROVENANCE.toml)

Run from `semantics/starstream-krs` with the configured KRS executable and `STARSTREAM_NATIVE_AST_ORACLE` set to the verified frozen observer.

```sh
leaf=syntax/kink/abis-effects/underscore-structured-pattern
"$KRS" kink compare --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --locked
"$KRS" kink query --corpus "$leaf" --no-explain
"$KRS" kink query --corpus "$leaf" --no-explain --locked
```
