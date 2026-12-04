# Enum record literal let-else guest execution

Both peers execute the same source and named embedded test.
KRS checks the source through the ordinary module graph and reads ordered `Observations::Value` application events from guest execution.
The native peer runs the same source in Wasmtime through the scalar-event observer attested at Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.

| Source | Distinguishing observation | Ordered events |
| --- | --- | --- |
| `payload-fallback.star` | Three matching literals allow mutation of the named payload. Each incorrect field or tag emits the fallback marker once and returns the outer parameter. | `[42,99,-19,99,-19,99,-19,99,-19]` |
| `nested-enum-payload.star` | The nested literal and both enum tags must match. Each failing test returns through the fallback. | `[42,-31,-31,-31]` |
| `unguarded-variant-control.star` | The existing positional and record variant controls retain their ordered events. | `[42,-31,42,-41]` |

The checked artifact uses a Boolean match block to bind and test a candidate payload, then selects the success body or the single lexical fallback.
The scope covers Boolean and nonnegative integer literals within named enum payloads on the let-else path.

From `semantics/starstream-krs`:

```sh
leaf=interpret/kink/enum-record-literal-fallback
export STARSTREAM_ENUM_RECORD_LITERAL_GUEST_NATIVE=/absolute/path/to/pinned/runtime-output
bun interpret/kink/disclosure-execution/build-native.ts /absolute/path/to/pinned/archive "$STARSTREAM_ENUM_RECORD_LITERAL_GUEST_NATIVE"
"$KRS" kink compare --corpus "$leaf" --jobs 1 --locked
```
