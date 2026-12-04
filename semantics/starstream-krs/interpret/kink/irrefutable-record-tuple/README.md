# Irrefutable nested record tuple execution

Both peers execute the same source and named embedded test.
KRS checks the source through the module graph and observes ordered `Observations::Value` application events.
The native peer executes the same source in Wasmtime through the scalar-event observer attested at Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.

| Source | Witness | Events |
| --- | --- | --- |
| `irrefutable-guest.star` | A public mutable record binding traverses two anonymous tuples and an ordinary record. Both wildcard fields can differ. The success body mutates the nested bound value. | `[42,17]` |
| `fallback-control.star` | The existing named record with a refutable tuple field retains its success and fallback. | `[42,-19]` |

The guest uses the ordinary record and tuple projection paths.
The [checker corpus](../../../typecheck/kink/irrefutable-record-tuple/README.md) compares the errors for patterns that require a fallback.

From `semantics/starstream-krs`:

```sh
leaf=interpret/kink/irrefutable-record-tuple
export STARSTREAM_IRREFUTABLE_RECORD_TUPLE_GUEST_NATIVE=/absolute/path/to/pinned/runtime-output
bun interpret/kink/disclosure-execution/build-native.ts /absolute/path/to/pinned/archive "$STARSTREAM_IRREFUTABLE_RECORD_TUPLE_GUEST_NATIVE"
"$KRS" kink compare --corpus "$leaf" --jobs 1 --locked
```
