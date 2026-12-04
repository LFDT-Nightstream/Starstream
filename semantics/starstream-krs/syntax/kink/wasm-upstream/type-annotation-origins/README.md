# Written type source origins

These peers cover all 40 single-file originals under `starstream-to-wasm/snapshots::inputs` at Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.
They compare 135 written type identifiers in 33 inputs, with seven empty controls.
Each token has its spelling and half-open UTF-8 byte range, together with the kind, spelling and identifier range of its immediate written owner.
The selected roles include formal parameters, results, event/effect/ABI signatures, record fields, variant payloads, storage fields and local annotations.
Nested generic and tuple elements retain the owner of the outer annotation.

The native observer reads the original AST sections verified by the frozen Rust wrapper under `INSTA_UPDATE=no`. It checks the receipt identity recorded in [native-baseline.toml](../../../../docs/native-baseline.toml).
The KRS peer walks typed KAST fields from the selected emitted parser Definition IR and reads their source ranges through the Wasm provenance sidecar.
Each peer verifies the original source bytes, including the linked hash-preimage source.

Three complete tuple-annotation ranges agree in `tuple.star`.
A separate report-only peer preserves the two original raw bounds for the result of `swap`. Native includes one following space at `[30,42)`, and KRS ends at `[30,41)`.
The type identifiers inside that annotation are in the required comparison.
Declaration, block and statement layout retain their own audit.

Set `STARSTREAM_KRS_PROVENANCE_BINDINGS` and `STARSTREAM_KRS_PROVENANCE_WASM` to the typed provenance WASM binding and binary.
Set `STARSTREAM_KRS_PARSE_IR` and `STARSTREAM_KRS_PARSE_DEFINITION` to matching artifacts emitted by the parser version being checked.
From `semantics/starstream-krs`, use the KRS diagnostic input definition to run the comparison.

```sh
leaf=syntax/kink/wasm-upstream/type-annotation-origins
krs kink emit --package starstream-diagnostic-input --definition main --corpus "$leaf"
krs kink compare --package starstream-diagnostic-input --definition main --corpus "$leaf" --jobs 2 --locked
```
