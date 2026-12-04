# Qualified variant and modified record checking

This corpus feeds identical source bytes to the canonical KRS module checker and the frozen native module checker at Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.
The required peer compares ordered diagnostic codes, severities and modules.
Successful KRS inputs also require a completed checked module graph.
The bare-variant and modified-record mode matrices reuse exact authored inputs from the syntax corpus `structured-binding-modes`.

Annotated qualified variants follow the existing variant planner with the declared type and qualifier context.
The initializer is checked before disclosure, the fallback is checked in the pre-binding scope, and the variant is checked against the subject type.
The record, positional variant and anonymous tuple cases without a fallback use the existing destructuring planner with the declared mutability and visibility.
A public mutable record field is changed and passed to a public formal to exercise both properties in the continuation.

The negative controls include mismatched initializer types, unbound initializers, missing record fields, immutable fields, private initializers, fallthrough, and refutable enum patterns without a fallback.
The precedence cases check E0003 before E0045 and fallthrough, E0045 before E0058, and E0058 before the bare variant payload error.

The observations cover the checker boundary.
Bare qualified bindings without a fallback and modified scalar literal patterns remain parser obligations.
Nested record patterns and variant payload pattern trees have separate model coverage.

Run from `semantics/starstream-krs` with the pinned KRS tool and `STARSTREAM_MODULE_CHECK_ORACLE` set to the frozen completion-census module checker.
The observer verifies that executable’s SHA-256 and requires the input bytes to match the fixture.

```sh
"$KRS" kink emit --corpus typecheck/kink/qualified-variant-and-record-bindings
"$KRS" kink compare --jobs 2 --locked --corpus typecheck/kink/qualified-variant-and-record-bindings
```
