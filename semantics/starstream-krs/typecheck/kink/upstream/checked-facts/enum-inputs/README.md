# Checked enum constructors in original Wasm fixtures

The two cases use the exact pinned `enum_simple.star` and `enum.star` inputs from Starstream revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
Both peers verify the source bytes against the pinned revision and read their respective checked artifacts.

| Source | Compared facts |
| --- | --- |
| `enum_simple.star` | `Message` declaration with `Ping` at ordinal 0 and a unit payload, then `Pong` at ordinal 1 with an `i64` positional payload |
| `enum.star` | `Foo` declaration with `Bar(bool)` then `Baz(i64)`, the `accepts_foo(foo: Foo)` signature, and the resolved helper calls in `get_bar` and `get_baz` with checked constructor arguments `Foo::Bar(true)` and `Foo::Baz(2)` |

Constructor facts retain the owning enum, variant name and ordinal, and the actual checked payload type and value.
Native derives the ordinal from its checked constructor target and resolves the ordinary call by declaration ID.
KRS derives the ordinal from the checked variant term and resolves the helper through the checked module-qualified call target.
The projected enum name is valid for these inputs because the KRS adapter requires the constructor's checked structural layout to identify a unique declaration in the module.
The comparison covers ordered layout, constructors and helper arguments. Full typed-tree serialization, runtime values, and component ABI have separate evidence.

Run from `semantics/starstream-krs` with `KRS` configured. The shared builder compiles only the pinned checker and observer.

```sh
leaf=typecheck/kink/upstream/checked-facts/enum-inputs
bun typecheck/kink/upstream/checked-facts/build-native.ts "$leaf/native.rs" "$leaf/.native-oracle"
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --locked --jobs 2
```

Set `STARSTREAM_CHECKED_ENUM_ORACLE` to reuse an equivalent pinned executable.
