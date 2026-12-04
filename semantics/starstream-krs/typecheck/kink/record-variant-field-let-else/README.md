# Enum fields in ordinary record let-else

The initializer is an ordinary record in all seven fixtures.
A pattern may test the tag of a closed enum field, bind its payload and also bind another record field.
A nested tuple control places the same tag test in a tuple within the record.
The prelude control tests a closed Option field.

| Case | Frozen checker result |
| --- | --- |
| Positional variant field, unit variant field, tuple field with a variant, or closed Option field | Admitted |
| Refutable nested tag without a fallback | E0057 |
| Wrong nested constructor arity | E0024 |
| Nested positional constructor for an incompatible enum | E0025 |

The source bytes, ordered module diagnostics, and frozen native observer are pinned in [the provenance](PROVENANCE.toml).
The packaged native peer has been replayed on all seven requests.
The existing typed KRS parser accepts all seven sources.
The KRS checker comparison remains pending.

The existing variant binder plans constructor identity, arity and child bindings.
Ordinary record let-else can retain that plan through record and tuple projections, test the tag before accessing the payload, and use the existing scoped fallback.
The closed prelude path also needs to preserve the binding context currently used by ordinary record let-else.
This work belongs in recursive checker pattern planning.
The guest can reuse the existing typed projections and variant branch semantics.

From the Starstream KRS workspace, set STARSTREAM_MODULE_CHECK_ORACLE to the frozen module checker and run the comparison.

```sh
leaf=typecheck/kink/record-variant-field-let-else
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 1
"$KRS" kink compare --corpus "$leaf" --jobs 1 --locked
```
