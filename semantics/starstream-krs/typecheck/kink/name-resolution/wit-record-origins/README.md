# WIT record names in plain bindings

The frozen checker uses the original WIT record name when deciding whether a constructor pattern covers its subject.
An unaliased `PublicKey` constructor and the qualified `ledger::PublicKey` constructor cover the record.
Importing `PublicKey` as `WireKey` makes the type available under that name, while a plain `WireKey { dummy }` pattern reports E0057.
An unrelated source record with the same field layout also reports E0057.
The nested record and tuple controls preserve that distinction inside source records.
The wildcard, let-else and record-literal controls cover the nearby admitted forms.

Both checkers use the real `starstream:std/ledger` PublicKey layout.
The native receipt binds the precise source bytes and the frozen checker executable.
The KRS observer loads the existing typed WIT catalog and checks each input through the module graph.

Set `STARSTREAM_MODULE_CHECK_ORACLE` to the frozen module checker.

```sh
leaf=typecheck/kink/name-resolution/wit-record-origins
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
```
