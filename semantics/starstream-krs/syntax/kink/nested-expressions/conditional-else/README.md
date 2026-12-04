# Conditional initializers and let-else

The eight parser comparisons use Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a` and the pinned KRS source grammar.
The original `conditional-expression-control` input takes the first `else` as part of its conditional initializer.
The no-else control retains a conditional without an else branch.
The grouped control attaches its following `else` to the binding.
A complete conditional followed by a second `else` has an independent binding fallback.

The native parser consumes an initializer's conditional branches before the statement parses a binding fallback.
The KRS grammar gives binding-fallback productions a lower rank when another complete parse exists.
The normalized AST comparison also checks terminal and tuple bindings, a conditional chain, and an ordinary scalar fallback.

Use the completion-pin native AST observer linked as described in the [original parser comparison](../../upstream/completion-target/README.md).
The corpus uses the same pin and executable digest checks and verifies each request against the source digests in `PROVENANCE.toml`.

```sh
leaf=syntax/kink/nested-expressions/conditional-else
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
```
