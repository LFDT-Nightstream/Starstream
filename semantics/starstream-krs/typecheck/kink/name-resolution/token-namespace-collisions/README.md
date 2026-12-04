# Token mint namespace collisions

A token's named aliases carry its mint namespace.
Both named-token and path-namespace import orders report E0063 for a shared spelling.
Separate aliases and fully qualified mint calls are admitted.
These cases exercise static resolution of ordinary source declarations.

If an imported path alias already occupies a local token's mint namespace, the token type and later helpers are retained.
A downstream path import can use that type with a new namespace of the same spelling.
Attempting to call the unavailable mint gives E0017.
Invalid mint annotations and duplicate mint names report E0011 and E0013 respectively before namespace publication is attempted.

The peers compare admission and ordered diagnostic modules, codes and severity using the exact frozen source workspaces recorded in PROVENANCE.toml.

From the Starstream KRS workspace, set KRS and STARSTREAM_MODULE_CHECK_ORACLE to the configured executable and the attested frozen module checker.

```sh
leaf=typecheck/kink/name-resolution/token-namespace-collisions
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 2
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked --cache "$(mktemp -d)"
```
