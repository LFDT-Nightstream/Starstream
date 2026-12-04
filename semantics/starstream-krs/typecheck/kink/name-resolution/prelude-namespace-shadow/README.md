# Prelude enum namespace aliases

The native compiler puts both Option and Result into the prelude namespace.
An explicit path alias for either spelling reports E0063.
An ordinary alias imports the unchanged provider and admits the qualified call.

The cases share the diagnostic observer from the resource namespace corpus.
They use the ordinary module checker graph and the exact completion-pin native executable.
PROVENANCE.toml records the source bytes, pin, executable fingerprint and ordered observed diagnostics.

From the Starstream KRS workspace, set KRS and STARSTREAM_MODULE_CHECK_ORACLE to the configured executable and the attested frozen module checker.

```sh
leaf=typecheck/kink/name-resolution/prelude-namespace-shadow
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 2
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked --cache "$(mktemp -d)"
```
