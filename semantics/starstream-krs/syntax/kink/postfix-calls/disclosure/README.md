# Postfixes on disclosure expressions

Frozen Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a` parses `disclose(expr)` as a primary expression before applying field and call suffixes.
KRS previously placed `Disclose` in the prefix unary priority group and refused to use it directly as a field receiver or a callee.
Putting disclosure in the primary priority group retains its existing source term and lets postfixes apply outside its closing parenthesis.

The locked source corpus compares 24 admission results and all 20 accepted normalized ASTs.
The controls include direct field, method and call suffixes, grouping on either side of disclosure, negation, infix composition, and conditional expressions both within a disclosure operand and as a neighboring postfix receiver.
The four malformed inputs cover missing delimiters, an empty disclosure operand, and a repeated call separator.
Three already admitted controls for grouping, infix and conditional field access retain byte-identical typed KAST across the priority change.

A separate frozen checker probe accepts the disclosed field and the UTXO public method inputs.
It reports E0029 for `disclose(p)()` when `p` is an integer.
The source comparison observes the parsed call and leaves the checker policy for computed callees to the [checker evidence](../../../../typecheck/kink/postfix-calls/README.md).

Run from `semantics/starstream-krs` using the pinned KRS tool and `STARSTREAM_NATIVE_AST_ORACLE` pointing at the observer built from the frozen compiler and current AST projection.

```sh
"$KRS" kink emit --corpus syntax/kink/postfix-calls/disclosure
"$KRS" kink compare --jobs 2 --locked --corpus syntax/kink/postfix-calls/disclosure
```
