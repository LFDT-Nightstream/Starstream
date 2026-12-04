# Local callable collision with an imported alias

An intermediate module imports a callable as choose and then declares its own choose.
The native checker processes the imports first and diagnoses a valid conflicting local signature as E0013.
It keeps later registered declarations available to the importing modules.
A malformed local signature reports E0011 before attempting the conflicting publication.
The controls also import a coordination script, event, and effect under the same alias before the conflicting local helper.
Each reports E0013 in the declaring module and continues checking the later helper in the importing module.

The named and namespace cases call the surviving later helper before a deliberately missing call.
The downstream E0001 proves that checking reaches the suffix.
A wrong argument to later gives E0031 instead.
The intermediate module exposes neither the imported choose nor its refused declaration, so a named import of choose gives E0037.
Reversing import and declaration text preserves the import-first behavior.
A truly missing import prevents later from being available and gives E0037 in both modules.

The comparison observes the ordered diagnostic families, reporting modules and severity on the exact source files recorded in PROVENANCE.toml.
The earlier qualified-annotations collision case compares only the first diagnostic.
The fixture with the deliberately missing call removed hits the native unused typed-definition panic already tracked under module.retained-declaration-recovery.
The test cases here observe ordered checker results by retaining a downstream diagnostic.

From the Starstream KRS workspace, set KRS and STARSTREAM_MODULE_CHECK_ORACLE to the configured executable and the attested frozen module checker.

```sh
leaf=typecheck/kink/name-resolution/import-local-callable-publication
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 2
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked --cache "$(mktemp -d)"
```
