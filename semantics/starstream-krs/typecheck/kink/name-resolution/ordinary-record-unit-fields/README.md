# Unit fields in ordinary record patterns

Six authored source fixtures compare exact module diagnostics with the frozen Starstream checker.

| Source | Frozen behavior |
| --- | --- |
| ordinary-unit-binding | An ordinary let with no fallback checks the unit field and binds the sibling. |
| ordinary-unit-match | A name-bearing nested record and a unit sibling cover the ordinary record's domain. |
| unit-binding-wrong-type | A unit pattern for a Boolean field reports E0008 in a binding. |
| unit-match-wrong-type | A unit pattern for a Boolean field reports E0008 before exhaustiveness in a match. |
| unit-before-unknown-field | The failed unit type check reports E0008 ahead of the later unknown field. |
| unknown-field-before-unit | The earlier unknown field reports E0018. |

The required projection compares the ordered diagnostic codes and their owning module. The KRS peer also requires a published checked graph for a successful case.
The valid match reuses the exact source identified for the matrix unit-index rule.
Once unit has been checked it contributes no runtime test. The typed projection still binds the sibling.

Run with the frozen STARSTREAM_MODULE_CHECK_ORACLE from the semantics/starstream-krs directory.

```sh
leaf=typecheck/kink/name-resolution/ordinary-record-unit-fields
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 1
"$KRS" kink compare --corpus "$leaf" --jobs 1 --locked
```
