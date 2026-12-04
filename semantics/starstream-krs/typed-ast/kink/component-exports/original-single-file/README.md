# Freestanding coordinator interfaces in original Wasm snapshots

This corpus compares the freestanding coordinator export set in the WIT sections of the original `starstream-to-wasm/snapshots::inputs` selector at Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.
It covers the 30 fixtures whose complete coordinator signatures use scalar parameters and results.
Seventeen fixtures export 19 coordinators. Thirteen fixtures have an empty freestanding coordinator set, including sources with resource interfaces and embedded tests.
Both observers verify the source bytes against the frozen Git revision.

The KRS observer checks the original entry and plans its coordinator export names with the typed component interface configuration.
The native observer uses the compiler's single-entry loader and decodes the compiled component in Wasmtime. It selects top-level functions and excludes the functions whose external IDs mark them as embedded tests.
The peer check preserves each export spelling, ordered parameter names and types, and the ordered result types. It compares Unit with an empty result sequence. Export set order is canonicalized by spelling.

The remaining eight WIT-bearing inputs use a structured, imported or handle type in at least one coordinator signature.
Event imports, resource interfaces, embedded-test outcomes, physical WIT and generated Core Wasm have separate comparisons or dispositions.

From the KRS workspace, use the prepared archive and the Cargo JSON artifacts from the frozen native bitwise test build.
The linker verifies the archive source trees and package identities before linking the native observer.

```sh
leaf=typed-ast/kink/component-exports/original-single-file
bun "$leaf/link-native.ts" "$frozen_native_workspace" "$bitwise_cargo_artifacts"
"$KRS" kink emit --package starstream-diagnostic-input --definition main --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 3 --locked
```

Set `STARSTREAM_SINGLE_COORDINATOR_WIT_ORACLE` when storing the observer and its provenance file outside the leaf.
