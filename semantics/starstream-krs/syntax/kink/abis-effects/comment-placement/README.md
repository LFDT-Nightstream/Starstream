# Comments at ABI and handler terminal boundaries

The language specification states that comments and whitespace may appear between terminal tokens.
These 25 authored inputs put one comment between complete terminals.
The 13 ABI positions cover the header, effect name and formals, result arrow and semicolon, and event and method formal types.
The 12 handler positions cover the clause, outer argument list, nested tuple and record patterns, and body delimiters.
[Language rule](../../../../../../docs/language-spec.md#comments-and-whitespace) · [Exact boundaries](PROVENANCE.toml)

The frozen native parser refuses all 25 original sources.
KRS admits them and produces the same full normalized AST as the corresponding comment-erased control.
Both parsers agree on the two control ASTs.
The snapshot view preserves the exact native refusals, and the report-only admission view records the disagreements.
The required end projection compares each original KRS AST with a fresh native parse of its declared erased control.
The observer selects the control by the exact commented source digest.

The native ABI parser collects comments between ABI members and before the closing brace.
The existing matching controls cover comments in an empty ABI, before its first member, between members, and after its last member.
The effect-signature and handler parsers use whitespace padding at the measured positions.
[ABI member controls](../nested-boundaries/README.md) · [Native ABI parser](../../../../../../starstream-compiler/src/parser/definition/abi.rs) · [Native handlers](../../../../../../starstream-compiler/src/parser/statement.rs#L94)

Separate controls interrupt `->`, `::`, or the name `Reply` inside one terminal.
Both parsers refuse the interrupted sources and admit their intact forms.
The spaced Unit discrepancy remains outside this cohort.

Run from `semantics/starstream-krs` with `STARSTREAM_NATIVE_AST_ORACLE` set to the frozen binary recorded in [PROVENANCE.toml](PROVENANCE.toml).

```sh
leaf=syntax/kink/abis-effects/comment-placement
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink accept --corpus "$leaf" --projection native-comment-refusal
"$KRS" kink compare --corpus "$leaf" --jobs 2
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
```
