# Original Wasm fixtures at the checked body boundary

The two observers check the same 27 source files from Starstream `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
The fixture transport verifies every file against that revision.
Cardano and ledger WIT catalogs are verified against the same revision when the checked source imports them.

The required KINK comparison covers each source's normalized checked bodies.
It retains ordered definitions and tests, typed operands, resolved call targets, ordered variant tests and bindings, and local resource members.
The variant let-else projection compares the tested variant and success continuation with the fallback's explicit return.
The private UTXO method projection compares the local member's owner, declaration index, body and call target.
Other [original body cohorts](../../../../../docs/wasm-snapshot-assertion-audit.md) cover effects, resources, and tuple and match bodies.
The checked tree of `effect_early_return.star` remains an open difference because the pinned compiler retains the typed raise after the return.

Run from `semantics/starstream-krs` with the pinned KRS executable.

```sh
leaf=typecheck/kink/upstream/checked-facts/wasm-complete-source-bodies
bun typecheck/kink/upstream/checked-facts/build-native.ts typecheck/kink/upstream/checked-facts/native.rs "$leaf/.native-oracle"
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --locked --jobs 2
```

`STARSTREAM_CHECKED_WHOLE_SOURCE_ORACLE` can point to the previously built pinned observer so all 27 comparisons share that build.
