# Original bitwise Core calls

This corpus compares the canonical KRS guest with native Core Wasmtime for the 50 runtime assertions in five Starstream bitwise integration selectors at revision `583a8b2511f3ada84e9d10e2977b357e8bbc468a`. It covers 37 checked calls and 13 wrapping calls, including both comparison values, signed and unsigned carriers, subword wrapping, and a trap from an expression whose result is discarded. [Original assertions](../../../../../../starstream-to-wasm/tests/bitwise.rs)

The syntax package owns the exact source files and their hashes. The assertion inventory records Core export names, argument expressions, carrier, overflow mode, and assertions. The generator parses the original files in KRS and elaborates their disjoint module graph in one checker invocation. Each runtime case uses the typed module for its original source. The native peer reuses the pinned test harness's compiler setup and independently runs the original Core call. The projection observes the completed value or integer trap. [Source inventory](../../../../syntax/kink/bitwise-upstream/SOURCES.toml) [Assertion inventory](../../../../docs/main-reference-delta.toml)

Run from `semantics/starstream-krs` with `KRS` pointing to the pinned executable. Pass a checkout or reduced native archive at the frozen revision. The build selects compiled libraries from the original bitwise test's offline Cargo build, so it reuses an archive's warmed target.

```sh
bun interpret/kink/overflow/original-bitwise/build-native.ts <frozen-native-workspace>
bun interpret/kink/overflow/original-bitwise/generate.ts
"$KRS" kink compare --corpus interpret/kink/overflow/original-bitwise --locked --jobs 2
```

Set `STARSTREAM_NATIVE_BITWISE_ORACLE` to use an observer from another build location. Keep its matching `.provenance.json` beside it.
