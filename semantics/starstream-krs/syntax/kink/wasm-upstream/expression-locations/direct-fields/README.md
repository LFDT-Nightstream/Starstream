# Direct expression fields

This corpus compares native AST and KRS typed parser occurrences for the 40 original single-file Wasm snapshot fixtures at Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.
It projects the syntactic role, exact spelling, and half-open byte range from each observer, ordered by their source position.
The observations cover 70 bare callees, 18 method names, three standalone member names, six yield ABI names, the two narrowing identifiers of `if_abi.star`, and both `error` expressions.
The remaining 18 fixtures have no applicable fields.

The native observer reads the typed `Identifier.span` or `Spanned<Expr>` in the entry module.
The KRS observer resolves source constructor fields through the matching Definition IR and reads their typed KAST occurrence paths.
A lone yield ABI occupies the list slot directly.
For a sequence the observer uses each list constructor's identifier field and the last bare identifier when the tail has no comma.
Each observer publishes its original ranges.
Native expression padding, method-head wrappers and whole yield expressions have their own [compound range audit](../compound/AUDIT.toml).
The [source inventory](../qualified/SOURCES.toml) pins each original input and the hash-preimage dependency is checked at the same boundary as the previous comparisons.

Reuse the pinned Rust observer for `native.rs` with the `--direct-expression-fields` mode.
The [provenance](PROVENANCE.toml) records the native executable, the frozen compiler library artifacts and their Cargo receipt.
Select the TypeScript entrypoint and Wasm artifact exposing `parseProgramWithProvenance` using the existing [typed Wasm API prototype](../../../../../docs/krs-typed-source-origins.md).
Set `STARSTREAM_KRS_PARSE_DEFINITION` and `STARSTREAM_KRS_PARSE_IR` to the two outputs from the same `starstream-syntax:parse` emission.

```sh
export STARSTREAM_NATIVE_DIRECT_FIELDS=/path/to/native-observer
export STARSTREAM_KRS_PROVENANCE_BINDINGS=/path/to/k-rust-wasm/typescript/index.ts
export STARSTREAM_KRS_PROVENANCE_WASM=/path/to/k-rust-wasm/generated/bindings_bg.wasm
export STARSTREAM_KRS_PARSE_DEFINITION=/path/to/parse/definition.k
export STARSTREAM_KRS_PARSE_IR=/path/to/parse/definition-ir.json
export STARSTREAM_UPSTREAM_SHA256LIB=/path/to/sha256lib.wasm
leaf=syntax/kink/wasm-upstream/expression-locations/direct-fields
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
```
