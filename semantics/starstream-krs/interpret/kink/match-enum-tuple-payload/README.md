# Source-ordered enum payload matches in the guest

The same authored sources run through the frozen compiler and Wasmtime and through the KRS checked graph and guest.
The Boolean case tests overlapping rows with the same outer tag and named fields in source order different from their declaration.
The integer case tests normalized decimal and radix values with different Boolean siblings.
The subject evaluation case emits a marker before matching.
It reaches a later row in each call and emits the marker exactly once per call.

From `semantics/starstream-krs`, set `STARSTREAM_MATCH_ENUM_TUPLE_GUEST_NATIVE` to the frozen disclosure observer directory.
The adapter verifies its provenance.

```sh
"$KRS" kink compare --corpus interpret/kink/match-enum-tuple-payload --jobs 1 --locked
```
