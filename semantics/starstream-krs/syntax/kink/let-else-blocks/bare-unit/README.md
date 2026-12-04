# Bare qualified variant patterns in let-else

These authored syntax controls compare source acceptance and normalized AST with the native parser at Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.
They cover continuing and terminal bare unit patterns, `Option::None`, a module-qualified path and an unchanged fallback block.
Scalar, tuple and record let-else and a qualified match preserve their pre-change AST.
Both parsers reject a missing semicolon or missing fallback braces.

The source term retains the qualified path and selects the existing continuing or terminal destructuring statement.
The syntax projection keeps the fallback block and the subsequent body distinct.
The duplicate-binding and fallback-shadow examples establish source shape only.
Original parser selectors remain in the [parent corpus](../FLOW.toml).

Set `STARSTREAM_NATIVE_AST_ORACLE` to the pinned native parser observer and run from `semantics/starstream-krs`.

```sh
leaf=syntax/kink/let-else-blocks/bare-unit
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
```
