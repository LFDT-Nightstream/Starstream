# Original parser corpus at the completion target

The target comparison reuses the exact 100 source registrations from the [original parser corpus](../FLOW.toml).
It compares all 100 admission results and the normalized ASTs of the 94 accepted fixtures at Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.
The [source inventory](SOURCES.toml) records the native selectors, source hashes and the original declaration, expression, statement or comment wrapper.
The frozen compiler census passed all 100 original selectors independently.
The six malformed cases assert rejection, and two contract cases assert admission.
The original debug assertions for the other 90 applicable selectors ran natively.
Each snapshot matched byte-for-byte between the earlier audit pin and the completion revision, and each snapshot's source description reconstructed the exact registered input.
The KINK projection compares normalized AST structure, and the native receipt covers the Rust debug text and raw span fields.
The two comment-plus-contract wrappers have joined admission and AST results, while their original raw comment assertions remain open for KRS.
The [assertion audit](../../../../docs/main-reference-delta.toml) records the native log digest and snapshot bundle digest.

The original malformed declarations precede the expression and statement fixtures in the target flow.
These cases retain the original source spellings while exercising the parser after it adds bitwise and shift precedence and token lookahead.
The dedicated bitwise corpus covers the new operators and malformed angle-token controls.
The [historical lock](../kink.lock) retains its original observations.

To reproduce the snapshot bundle digest, collect the existing snapshot paths from `SOURCES.toml`.
For the nine inline import registrations, use `starstream-compiler/src/parser/definition/snapshots/starstream_compiler__<selector>.snap` with each selector's `::` replaced by `__`.
Use `git show REVISION:PATH` to read the files at each native pin, and check that each pair has identical bytes.
Sort rows of `[selector, path, sha256]` by selector and hash the UTF-8 bytes of the JSON array serialized without spaces.

From the KRS workspace, link the native observer using the frozen compiler libraries and Cargo JSON artifacts of the target bitwise test build.

```sh
leaf=syntax/kink/upstream/completion-target
bun "$leaf/link-native.ts" "$frozen_native_workspace" "$bitwise_cargo_artifacts" "$hex_rlib"
"$KRS" kink emit --package starstream-syntax --definition parse --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 3 --locked
```

Set `STARSTREAM_TARGET_PARSER_ORACLE` if the native executable and matching provenance file are stored outside the leaf.
