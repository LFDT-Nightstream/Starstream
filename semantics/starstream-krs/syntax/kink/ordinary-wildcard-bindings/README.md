# Ordinary wildcard binding source syntax

The syntax comparison parses the same 27 authored sources as the [ordinary wildcard checker corpus](../../../typecheck/kink/ordinary-wildcard-bindings/FLOW.toml).
The scalar binding matrix crosses four qualifier modes, inferred or annotated names, and terminal or continuing statements.
It includes repeated wildcards, underscore-prefixed names, and occurrences of `_` in expression and assignment positions.
Initializer and annotation error controls enter this corpus at the source parse boundary.

The native parser emits a wildcard pattern for the exact `_` token and a name pattern for `_name`.
The normalized source AST carries `Id("_")` for that reserved wildcard spelling and `Id("_name")` for the ordinary name.
The existing scalar declaration constructors retain qualifiers, annotations and continuations.
Neighboring controls cover braced fallbacks, tuple and record fields, a named positional pattern, and an ordinary qualified variant.

The locked comparison covers admission for 38 sources, including three malformed declarations, and normalized ASTs for all 35 admitted sources.
Malformed controls cover a missing annotation, modifier order and a missing semicolon.
The checker corpus observes scope and diagnostic behavior for the same 27 source inputs.

Run from `semantics/starstream-krs` with the pinned KRS tool and `STARSTREAM_NATIVE_AST_ORACLE` pointing to the observer built from the frozen compiler and the native AST projection.

```sh
"$KRS" kink emit --corpus syntax/kink/ordinary-wildcard-bindings
"$KRS" kink compare --jobs 2 --locked --corpus syntax/kink/ordinary-wildcard-bindings
```
