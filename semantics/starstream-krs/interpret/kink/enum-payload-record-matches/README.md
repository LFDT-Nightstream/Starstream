# Guest execution of record patterns in enum payloads

The named and positional fixtures have the same record test in different enum payload forms.
Each guest calls the selected arm with both Boolean values, then calls the other tag and the empty tag.
The expected events are `[41, 58, 5, 6]`.
The foreign-record arm after a catchall is accepted by the frozen compiler.
The guest tests that the earlier catchall still wins and emits `[0, 0]`.

The native peer uses the attested Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a` disclosure observer.
The KRS peer runs the checked graph through the interpreter and verifies the event declaration, order, and values.
The [checker corpus](../../../typecheck/kink/name-resolution/enum-payload-record-origin/README.md) separately observes diagnosis and admission.

Set `STARSTREAM_ENUM_PAYLOAD_GUEST_NATIVE` to the directory that contains the pinned disclosure observer and its provenance.

```sh
leaf=interpret/kink/enum-payload-record-matches
"$KRS" kink compare --corpus "$leaf" --jobs 2
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
```
