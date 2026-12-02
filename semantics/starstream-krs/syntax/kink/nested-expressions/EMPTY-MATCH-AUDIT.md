# Empty match delimiter and checker audit

The native parser at `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a` rejects all four exact `different-native-*-empty-match` cases before type checking.
The scrutinee parser accepts `value {}` or `scope::value {}` as a struct initializer when it occupies the right edge of the scrutinee, including as the operand of `-` or the right operand of `+`.
The enclosing match then expects another opening brace at the function's closing `}`.
The source parser orders the struct initializer before the scoped-name primary deliberately.
The match grammar passes the full expression parser into its scrutinee and does not supply a separate delimiter rule.
The written grammar admits zero arms and zero record fields without explaining how to resolve that boundary. [Native primary](../../../../../starstream-compiler/src/parser/expression/primary/mod.rs) · [Native match](../../../../../starstream-compiler/src/parser/expression/primary/match_expr.rs) · [Language grammar](../../../../../docs/language-spec.md#L257)

On the existing emitted K definition, marking the empty match production `avoid` and the empty record constructor `prefer` left the four KRS parse results byte-identical.
Each still parses as an empty match.
The same edit made the previously matched `match value {} {}` control ambiguous between a match followed by a block and a match over the empty struct constructor.
Production ranking selects among complete derivations, while the native parser commits to a successful primary before it sees whether the enclosing match can complete.
Leave the four parser rows open until the source grammar specifies that commit or defines the empty braces as the match delimiter.
A native-compatible change has to model that local choice across the right edge of expressions, including prefix and infix operands. [Source cases](FLOW.toml)

The pinned compiler parsed the grouped scalar, grouped right operand, and integer-literal controls and reported non-exhaustiveness (E0027).
The field receiver control reported E0021 first.
The second brace pair let the checker see an unknown struct (E0016) in `match value {} {}`.
Parenthesized `scope::value` reported E0017, and parenthesized `-value` reached E0027.
An empty enum declaration did not make its zero-arm match exhaustive in the pinned compiler.
The checker infers the scrutinee and then checks arm coverage, so these diagnostics are independent of the four parser rejections. [Native inference](../../../../../starstream-compiler/src/typecheck/infer.rs#L3598) · [Native exhaustiveness](../../../../../starstream-compiler/src/typecheck/exhaustiveness.rs#L784)

The pinned `match_expression` and `match_anonymous_tuple_pattern` parser selectors and the `non_exhaustive_match_error`, `exhaustive_match_with_wildcard`, and `match_unit_exhaustive` checker selectors passed.
The existing `empty-match-arm` fixture also checks successfully in both implementations. [Source cases](FLOW.toml)

The current locked checker corpus reports E0027 for the grouped empty-enum scrutinee in both implementations.
The bare qualified value and nonempty scoped block remain separate controls. [Checker corpus](../../../typecheck/kink/empty-match/README.md)

## Parser field refinement

The 28-source parser batch extended the four exact disagreements with a prefix Boolean expression, a qualified prelude name, and controls for grouping, calls, field access, literal right operands, and a second brace pair. The existing generated grammar agreed on 22. Changing production ranks retained the six false acceptances and made five positive cases ambiguous. A parser-only refinement of the empty-match scrutinee agreed on all 28 and retained byte-identical KAST for the 22 accepted cases.

The refined sort recognizes a scrutinee whose right edge cannot consume the next `{}` as an initializer. A bare scoped name leaves that edge open. Prefix forms inherit it from their operand and infix forms inherit it from their right operand. Grouping, calls, field selection, and an already-delimited record initializer close the edge. Nonempty match arms still use the existing expression sort.

KRS needs to apply this parser-only restriction to one constructor field using the declared production shapes. A refinement could name the closed leaves and the field that carries the property through each recursive form. The generator should preserve each existing constructor symbol and the precedence for both CLI and KINK parsing. The scratch refinement expands 37 productions and seven sort injections. Keeping that expansion in grammar generation preserves one typed AST definition. The four locked differences remain open pending the KRS feature or a Starstream decision on delimiter priority.
