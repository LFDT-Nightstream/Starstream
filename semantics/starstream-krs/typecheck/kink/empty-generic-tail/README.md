# Nested generic parameter annotations

These three authored sources exercise the ordinary checker after the parser admits a compact or spaced empty inner generic argument list. The frozen native module checker reports one E0042 on each of `compact.star` and `spaced.star`. The filled control has no diagnostics.

The KRS graph checks the same source through ordinary signature registration. `ScopedAnnotation` closes a compact inner list through `CloseOpenGeneric`. An empty `Option` list produces `generic-arity`, which propagates through the enclosing annotation and is retained as a signature diagnostic for `f`. The existing result-annotation projection also maps `generic-arity` to E0042. This peer compares ordered diagnostics with their module and severity. A successful KRS check must publish a typed module graph.

The source admission and normalized AST projection have separate [parser evidence](../../../syntax/kink/language/empty-generic-tail/README.md). This checker leaf compares diagnostic families and module identity.

Run from `semantics/starstream-krs` with `KRS` set to the pinned CLI and `STARSTREAM_MODULE_CHECK_ORACLE` set to the frozen module checker recorded in [PROVENANCE.toml](PROVENANCE.toml).

```sh
leaf=typecheck/kink/empty-generic-tail
"$KRS" kink emit --corpus "$leaf"
bun progress.ts run typecheck "$leaf" compare
bun progress.ts run typecheck "$leaf" compare --locked
```
