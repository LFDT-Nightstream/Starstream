# Enum type and variant namespace recovery

The checker publishes the enum type before attempting to publish its variant namespace.
A path alias in the defining module can prevent variant namespace publication.
The enum type and later helper still remain available to downstream modules.

The named and qualified type-import controls use the retained enum in parameter annotations.
A later alias can share a retained type's spelling in either import order because that type has no published namespace.
The native checker reports E0063 in the defining module before reaching the deliberately missing function in each consumer.
An attempted variant through the retained type reports E0017.
The same variant is admitted when the defining module's namespace is available.

The peers reuse the resource namespace diagnostic observer and compare admission, order, reporting module and family.
PROVENANCE.toml records the frozen input bytes, emitter-independent module checker identity and ordered diagnoses.

From the Starstream KRS workspace, set KRS and STARSTREAM_MODULE_CHECK_ORACLE to the configured executable and attested frozen module checker.

```sh
leaf=typecheck/kink/name-resolution/enum-namespace-recovery
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 2
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked --cache "$(mktemp -d)"
```
