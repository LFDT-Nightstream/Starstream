# Shared import spelling

A named import supplies the bare callable Port and a path namespace import supplies Port::leaf.
The names resolve independently in both source orders.
The missing-named-import case reports E0001 at the bare call.
The missing-namespace case reports E0017 on the qualified call.
The provider functions take different numbers of parameters.

The four entry sources are authored controls.
The corpus reuses north.star from the existing namespace fixture and leaf.star from the exact upstream non-re-export input.
The native checker at 583a8b25 provides the ordered source diagnostic codes and module identities in [the receipt](PROVENANCE.toml).

Run from the Starstream KRS workspace with the configured KRS executable and STARSTREAM_MODULE_CHECK_ORACLE pointing to the frozen native module checker.

```sh
leaf=typecheck/kink/name-resolution/shared-import-spelling
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 1
"$KRS" kink compare --corpus "$leaf" --jobs 1 --locked
```
