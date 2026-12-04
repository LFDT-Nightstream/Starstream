# Frozen target checked source facts

The eight cases compare the source-fed KRS checker with the compiler at Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.
The historical inputs cover both original ordering-expression fixtures and an addition control.
The five original bitwise scripts exercise typed operator nesting, signed and unsigned widths, Boolean comparisons, and a discarded shift.
The projection records declarations, checked statement and expression shapes, operand types, result types and binding references.
The existing source facts projection records ordinary integer literals by type and adds exact values where its existing literal projection requests them.

The [source inventory](SOURCES.toml) identifies original selectors and source hashes.
The [historical corpus](../README.md) retains its original reference revision and lock.
The target oracle uses the same native fact projection with the frozen compiler libraries.

From the KRS workspace, give the linker a frozen native workspace and the Cargo JSON artifact receipt from its bitwise test build.

```sh
leaf=typecheck/kink/upstream/checked-facts/completion-target
bun "$leaf/link-native.ts" "$frozen_native_workspace" "$bitwise_cargo_artifacts"
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
```

The linker reads compiler artifacts from the receipt and writes only the observer and its provenance file.
Set `STARSTREAM_TARGET_CHECKED_FACTS_ORACLE` if these outputs are stored outside the leaf.
