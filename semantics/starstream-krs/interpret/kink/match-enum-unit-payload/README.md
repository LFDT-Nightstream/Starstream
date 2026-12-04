# Guest execution of enum unit patterns

The same authored source runs through pinned Starstream and Wasmtime and through the KRS checked graph and guest.
The positional match combines the unit literal with Boolean alternatives and records scrutinee evaluation once per call.
The named match spells fields in reverse declaration order and emits the bound integer.
Both matches also exercise an alternate enum tag.

Set `STARSTREAM_MATCH_ENUM_UNIT_GUEST_NATIVE` to the frozen disclosure observer directory.
The adapter verifies its provenance.

```sh
"$KRS" kink compare --corpus interpret/kink/match-enum-unit-payload --jobs 1 --locked
```
