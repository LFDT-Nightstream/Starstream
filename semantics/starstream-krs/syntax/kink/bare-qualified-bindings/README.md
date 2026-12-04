# Bare qualified bindings without else

This corpus compares parser admission against frozen Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a` on 35 authored sources.
It compares the normalized AST on all 32 admitted sources.
The sources include terminal and continuing bare qualified bindings with each qualifier and with inferred or explicit annotations.
Adjacent ordinary names, tuple and record products, positional enum patterns, and qualified patterns with a fallback keep their established source terms.
Three malformed sources exercise the qualified name, annotation and statement terminator.

The existing ordinary, modified and annotated structured binding terms take `DestructuringPattern`, which contains qualified names.
The normalized AST preserves the qualified name, annotation, qualifier, subject and continuation in the corresponding existing fields.
The parser-only multipart qualified case leaves module lookup to the checker.
Checker diagnostics and declaration coverage have their own [comparison](../../../typecheck/kink/variant-binding/bare-qualified/README.md).

Run from `semantics/starstream-krs` with the pinned KRS tool and `STARSTREAM_NATIVE_AST_ORACLE` pointing to the observer built from the frozen compiler and current AST projection.

```sh
"$KRS" kink emit --corpus syntax/kink/bare-qualified-bindings
"$KRS" kink compare --jobs 2 --locked --corpus syntax/kink/bare-qualified-bindings
```
