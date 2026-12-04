# Source record declaration origins

The workspace has two equal structural record shapes with distinct declared names.
The entry uses a local record, a named import alias, and a namespace-qualified type and constructor.
Calls exchange values between the two structurally equal declarations.

The KRS observer reads the published provider and local declarations, then the selected entry's local, alias, and namespace bindings from the actual graph checker cells.
The selected alias key is Position and its declaration name is Point.
A separate artifact assertion verifies the types and field order of all three annotations and constructed values.
The snapshot records the emitted names and structure. The pinned module checker independently observes source acceptance.

From `semantics/starstream-krs`, point `STARSTREAM_MODULE_CHECK_ORACLE` to the frozen completion census checker.
The native adapter validates its executable SHA-256.
Capture the checked-state snapshot and replay the scoped comparisons after building the candidate checker.

```sh
leaf=typecheck/kink/name-resolution/record-declaration-origin
"$KRS" kink accept --corpus "$leaf" --projection record-declaration-and-structural-artifact
"$KRS" kink compare --corpus "$leaf" --jobs 1
"$KRS" kink compare --corpus "$leaf" --jobs 1 --locked
```
