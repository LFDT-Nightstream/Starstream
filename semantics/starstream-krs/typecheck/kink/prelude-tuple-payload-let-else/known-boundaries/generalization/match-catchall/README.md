# Match catchall lexical schemes

The two catchall fixtures read one bound Option twice to construct a pair, then read that pair at two requested types. The mixed-width case tests independent instantiation across reads of the catchall. The shared-width case tests reuse of one pair binding, and the separate-constructor control creates the pair without a catchall. The two negative fixtures separate scrutinee lookup from arm-body typing. The closed guest passes Some(43) and None through a named catchall and then matches the stored subject. Its two observable scalar events distinguish both results.

The peer compares checker diagnostics at the frozen Starstream pin and ordered guest events on the closed source. The KRS observer additionally checks lexical declaration slots and use sites. The native checker observer returns diagnostic outcomes. The guest comparison uses the checked artifact and actual Wasmtime execution of the same source.

[The frozen native receipt](native.json) binds all six source files by SHA-256. [The pre-fix KRS receipt](pre-fix-krs.jsonl) records the earlier lexical checker observation for the three open-carrier controls. On the mixed-width source the frozen native checker reported no diagnostics and the pre-fix KRS checker refused with assignment-mismatch. The pre-fix catchall put one type ref in the arm's name map without a scheme, so both reads led to one Option payload representative. After entry to a lexical scheme the two reads instantiate independent payloads. The repeated-representative claim remains in the separate [first-order equation corpus](../quantifier-equations/README.md).

Run from semantics/starstream-krs with KRS pointing to the pinned CLI, STARSTREAM_MODULE_CHECK_ORACLE to the frozen module-check observer, and STARSTREAM_DISCLOSURE_NATIVE to the provenance-attested frozen disclosure observer directory.

```sh
leaf=typecheck/kink/prelude-tuple-payload-let-else/known-boundaries/generalization/match-catchall
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 2
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
```
