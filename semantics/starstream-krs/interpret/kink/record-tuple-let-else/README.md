# Anonymous tuple patterns in record let-else execution

Both peers execute the same authored source and named embedded test.
KRS checks the ordinary module graph and reads ordered `Observations::Value` guest events.
The native peer runs the same source in Wasmtime through the scalar-event observer attested at Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.

| Source | Witness | Ordered events |
| --- | --- | --- |
| `record-tuple-fields.star` | A trailing-comma tuple field tests a Boolean and introduces a public mutable payload. | `[42,-19]` |
| `mixed-nested-fields.star` | A record field contains nested tuples and a nested record. Changing each Boolean or radix test separately triggers the fallback. | `[42,-27,-27,-27]` |
| `record-nesting-control.star` | The existing nested ordinary record source retains its success and failure behavior. | `[42,-31,-31]` |

The guest uses typed record and tuple projections from the saved subject.
The scope is anonymous tuples inside ordinary record `let-else` patterns, including further ordinary record and tuple children.
Anonymous tuples under enum payloads and record patterns without a fallback remain separate cases.

From `semantics/starstream-krs`:

```sh
leaf=interpret/kink/record-tuple-let-else
export STARSTREAM_RECORD_TUPLE_GUEST_NATIVE=/absolute/path/to/pinned/runtime-output
bun interpret/kink/disclosure-execution/build-native.ts /absolute/path/to/pinned/archive "$STARSTREAM_RECORD_TUPLE_GUEST_NATIVE"
"$KRS" kink compare --corpus "$leaf" --jobs 1 --locked
```
