# Anonymous tuple payloads in named enum let-else execution

Both peers execute the same authored source and named embedded test.
KRS checks the ordinary module graph and observes ordered `Observations::Value` guest events.
The native peer executes the source with the scalar-event observer pinned at Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.

| Source | Witness | Ordered events |
| --- | --- | --- |
| `payload-tuple-guest.star` | Two tuple fields contribute literal tests to the named variant. Either a wrong tag or a failed tuple test runs the lexical fallback once. A name/wildcard tuple also binds after a successful tag. | `[42,99,-19,99,-19,99,-19,37,-47]` |
| `nested-payload-tuple-guest.star` | Both tuple levels project from the same named payload. A wrong inner integer, outer Boolean, or tag reaches the fallback. | `[42,-27,-27,-27]` |
| `unguarded-variant-control.star` | Existing named and positional variant bindings retain their successful and fallback exits. | `[42,-31,42,-41]` |

The variant matcher gathers the tuple payload before inspecting its typed projections.
Successful bindings use the existing product steps.
The checked Boolean predicate shares the same source fallback for tag and payload failure.
Positional tuple payloads, inferred prelude payloads, match arms and no-fallback enum coverage remain separate.

From `semantics/starstream-krs`:

```sh
leaf=interpret/kink/named-enum-tuple-payload
export STARSTREAM_NAMED_ENUM_TUPLE_PAYLOAD_GUEST_NATIVE=/absolute/path/to/pinned/runtime-output
bun interpret/kink/disclosure-execution/build-native.ts /absolute/path/to/pinned/archive "$STARSTREAM_NAMED_ENUM_TUPLE_PAYLOAD_GUEST_NATIVE"
"$KRS" kink compare --corpus "$leaf" --jobs 1 --locked
```
