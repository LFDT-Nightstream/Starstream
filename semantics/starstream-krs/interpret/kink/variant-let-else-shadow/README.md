# Native record let-else fallback shadowing

This leaf preserves two authored sources and snapshots the actual pinned native checker and Wasmtime observations at Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.

| Case | Actual native checked references | Actual native lowering |
| --- | --- | --- |
| `record-fallback-shadow` | The outer parameter, fallback read and success read have the source name `value` and type `i64`. | The test emits `[43, 0]` for hit and miss. The miss supplied outer parameter `-7`. |
| `record-fallback-shadow-distinct-type` | The outer parameter and fallback condition have type `bool`. The successful pattern read has type `i64`. | Component validation reports `type mismatch: expected i32, found i64`. |

The native checker infers the fallback against the pre-pattern environment and installs the pattern bindings afterward.
The native lowering adds the pattern local to the block’s name map before emitting its decision tree.
The failure branch lowers the fallback against the resulting map.
The distinct-type source makes that difference observable at both levels. [Frozen checker](https://github.com/LFDT-Nightstream/Starstream/blob/583a8b2511f3ada84e9d10e2977b357e8bbc468a/starstream-compiler/src/typecheck/infer.rs#L2308) · [Frozen lowering](https://github.com/LFDT-Nightstream/Starstream/blob/583a8b2511f3ada84e9d10e2977b357e8bbc468a/starstream-to-wasm/src/lib.rs#L2582)

The required KINK view snapshots source digests, checker acceptance and the types of the fallback and successful references.
It also snapshots the actual execution payloads or component-validator error category.
The independent KRS guest compares the same source hashes, runs the checked embedded test, and emits `[43, -7]` and `[43, 11]` respectively.
Both guest snapshots passed joined locked replay. [Guest witness](guest/README.md)
The strict parity audit validates both required snapshots for each source and checks the request hashes, source hashes, and different native and guest observations. From `semantics/starstream-krs`, run `bun let-else-shadow-evidence.ts` to inspect the two verified pairs.

From `semantics/starstream-krs`, use a prepared pinned archive and the scalar event observer shared with the disclosure corpus.

```sh
leaf=interpret/kink/variant-let-else-shadow
export STARSTREAM_LET_ELSE_GUEST_NATIVE=/absolute/path/to/pinned/runtime-output
export STARSTREAM_LET_ELSE_SHADOW_CHECKER_NATIVE=/absolute/path/to/pinned/checker-output
bun "$leaf/build-checker.ts" /absolute/path/to/pinned/archive "$STARSTREAM_LET_ELSE_SHADOW_CHECKER_NATIVE"
bun interpret/kink/disclosure-execution/build-native.ts /absolute/path/to/pinned/archive "$STARSTREAM_LET_ELSE_GUEST_NATIVE"
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
```
