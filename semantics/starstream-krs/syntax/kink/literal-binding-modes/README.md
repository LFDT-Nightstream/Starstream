# Scalar literal binding source syntax

The KINK comparison uses frozen Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a` as the native parser reference.
It compares admission on 81 authored sources, including five malformed cases, and compares 76 normalized ASTs.
Sixty-one inputs reuse the source bytes from the [checker corpus](../../../typecheck/kink/literal-binding-modes/FLOW.toml).
That matrix crosses integer, Boolean and unit literals, four qualifier modes, annotations, and whether the statement has a fallback.

The literal binding head carries either the source literal or `AnnotatedBindingLiteral` with the literal and its type.
The ordinary statement cases observe both `LetLiteral` and `LetLiteralLast`.
The modified fallback cases observe both `LetElseModifiedLiteral` and `LetElseModifiedLiteralLast`.
Plain fallback controls exercise `LetElse`, `LetElseLast`, `LetElseTyped` and `LetElseTypedLast`.
Additional controls cover binary, octal and hexadecimal spelling, and adjacent tuple, record, name, wildcard and qualified fallback ASTs.
Malformed controls cover modifier order, missing type and statement delimiters, omitted fallback braces and a unary minus in literal-pattern position.

The AST comparison includes sources that parse successfully and later report static errors.
Type checking and diagnostic order are observed in the checker corpus.

Run from `semantics/starstream-krs` with the pinned KRS tool and `STARSTREAM_NATIVE_AST_ORACLE` pointing at the AST observer built from the frozen compiler and the AST projector.

```sh
"$KRS" kink emit --corpus syntax/kink/literal-binding-modes
"$KRS" kink compare --jobs 2 --locked --corpus syntax/kink/literal-binding-modes
```
