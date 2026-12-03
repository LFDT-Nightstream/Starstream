# Checked Option and Result bodies

Both observers read the exact original `let_else.star` and `option_result.star` sources at Starstream revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
The comparison covers the eight checked routines, including each prelude constructor's discriminant and payload, the ordered match arms and their payload bindings, the `let else` return, and the resolved calls between helpers.
The projection maps native binding names and KRS local slots to payload positions.
It expresses `let else` as a success arm followed by a default arm.
Native constructor expressions can carry fully resolved payload types with an empty `type_args` list. The common projection reads the ordered payload types.
Source locations, analyzer logs, and emitted Wasm have separate assertion boundaries. [Wrapper audit](../../../../../docs/wasm-snapshot-assertion-audit.md)

Run from `semantics/starstream-krs` with the configured KRS executable.

```sh
leaf=typecheck/kink/upstream/checked-facts/prelude-sums
bun typecheck/kink/upstream/checked-facts/build-native.ts "$leaf/native.rs" "$leaf/.native-oracle"
"$KRS" kink emit --corpus "$leaf"
bun progress.ts run typecheck "$leaf" compare --jobs 2 --locked
```

An existing observer built at the same pin can be selected through `STARSTREAM_CHECKED_PRELUDE_ORACLE`.
