# Bare qualified bindings and ordinary variant coverage

This corpus compares the emitted `starstream-typecheck:main` definition with the frozen native module checker at Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.
The definition and native checker receive the same source bytes.
The 31 authored controls include 13 accepted sources and 18 exact diagnostic-family checks.
The ordinary qualifier and annotation matrix uses the same cases as the [source AST corpus](../../../../syntax/kink/bare-qualified-bindings/README.md).

In an ordinary destructuring plan, `PlanVariantContinuation` uses a typed `QualifiedName` equation to select the same bare variant arm used by let-else.
`Pending::VariantBinding` checks that arm’s coverage before checking the continuation.
A unit variant covers a singleton enum.
A unit variant in a multi-variant enum and `Option::None` both give E0057 without a fallback.
A positional variant head without a payload gives E0025.
A record variant head without a payload, or an unknown member, gives E0001.
The initializer controls distinguish E0003 for an incompatible annotation and E0045 for a private subject of a public binding.
An invalid subject takes E0025 before coverage, and an incomplete match takes E0057 before an error in its continuation.

Modifier-bearing scalar literals remain a separate grammar task.
The current checker comparison exercises module-local variants and prelude resolution.
The source AST corpus separately checks a multipart qualified path.

Run from `semantics/starstream-krs` with the pinned KRS tool and `STARSTREAM_MODULE_CHECK_ORACLE` pointing to the frozen completion census executable.

```sh
"$KRS" kink emit --corpus typecheck/kink/variant-binding/bare-qualified
"$KRS" kink compare --jobs 2 --locked --corpus typecheck/kink/variant-binding/bare-qualified
```
