# Boolean record fields in let-else

The required checker comparison reuses three authored sources from the original Boolean record work at the frozen native pin.

| Source | Frozen diagnostic |
| --- | --- |
| wrong-field-type | E0008 for a Boolean literal pattern against an integer field |
| fallback-first | E0058 for a falling-through fallback before the same field type error |
| no-else | E0057 for a well-typed refutable field without a fallback |

The standalone hill-climb adds the identical two-fields source from the guest corpus.
Its checked pattern sees Boolean projections at declaration indices 2 and 1, in written pattern order. The successful branch projects the remaining value at index 0 and the fallback returns -25.
The guest comparison established ordered events [51,-25,-25].

| Mutation | First intended witness | Expected checker effect |
| --- | --- | --- |
| skip-boolean-field-type-constraint | wrong-field-type | The Boolean literal type error disappears. |
| check-record-pattern-before-fallback | fallback-first | The field type error takes precedence over fallback fallthrough. |
| project-fixed-boolean-record-field | two-fields | The first checked Boolean test reads field 1 instead of field 2. |

From the semantics/starstream-krs directory, supply the frozen STARSTREAM_MODULE_CHECK_ORACLE.

```sh
leaf=typecheck/kink/boolean-record-let-else
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 1
"$KRS" kink compare --corpus "$leaf" --jobs 1 --locked
hill="$leaf/hill-climb"
"$KRS" kink emit --corpus "$hill" --package starstream-typecheck --definition main
"$KRS" kink query --corpus "$hill" --no-explain
"$KRS" kink run --corpus "$hill" --full --compile-workers 1 --jobs 1 \
  --only skip-boolean-field-type-constraint --program wrong-field-type \
  --only check-record-pattern-before-fallback --program fallback-first \
  --only project-fixed-boolean-record-field --program two-fields
"$KRS" kink run --corpus "$hill" --full --compile-workers 1 --jobs 1
"$KRS" kink query --corpus "$hill" --no-explain --locked
"$KRS" kink run --corpus "$hill" --full --compile-workers 1 --jobs 1 --locked
```
