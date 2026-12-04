# Resource constructor namespace collisions

A named import of a UTXO brings its constructor namespace into the same lexical namespace space as a path alias.
Either order of the colliding imports reports E0063.
An empty UTXO still publishes an empty namespace.
The controls admit a separate path alias and a path alias that shares a record type's spelling.
An occupied type slot reports E0012 before checking constructor namespace occupancy.

When a local UTXO's constructor namespace collides with an imported alias, only its namespace publication fails.
The type and later helpers can still be used by downstream modules.
The type without a constructor namespace can share a new path alias.
Attempting the missing imported constructor fails with E0017.
The recovery controls deliberately give the importing module a diagnostic while checking the earlier declarations.

The peers compare admission and the ordered diagnostic modules, codes and severity from the exact workspaces recorded in PROVENANCE.toml.

From the Starstream KRS workspace, set KRS and STARSTREAM_MODULE_CHECK_ORACLE to the configured executable and the attested frozen module checker.

```sh
leaf=typecheck/kink/name-resolution/resource-namespace-collisions
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 2
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked --cache "$(mktemp -d)"
```
