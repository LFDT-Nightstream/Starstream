# Original shebang metadata

The original `empty.star` contains the shebang `#!comment 1\n` at UTF-8 bytes `[0, 12)`.
The original `add.star` has no shebang.
Both peers check the exact frozen source bytes and report the shebang as its range and source text, or as absent.

The native peer reads the `Program.shebang` field of the original AST snapshot verified by the frozen `starstream-to-wasm/snapshots::inputs` wrapper.
The KRS peer selects the raw typed `SourceFile` constructor and its shebang field through the parser Definition IR.
It reads the source occurrence range from the typed Wasm API before `ProgramOf` normalizes the declaration list.
[Native snapshot receipt](../../../../docs/native-baseline.toml) · [Source and snapshot identities](PROVENANCE.toml)

## Source admission boundary

A separate 26-source probe found ten admission disagreements that can be distinguished using the raw `SourceFile`, its shebang token range, and the source byte extent.
That comparison remains an admission dependency at the common source input boundary.
The normal parse facet, module loader and KINK program admission must share the rule before it changes source acceptance.
The two tested nonbreaking-space admissions and the existing CR and U+2028 line-comment differences retain their own scope.
The typed shebang occurrence is available today. Skipped comments still require scanner-layout observations.
[Typed source origins and layout](../../../../docs/krs-typed-source-origins.md)

Set `STARSTREAM_KRS_PROVENANCE_BINDINGS` and `STARSTREAM_KRS_PROVENANCE_WASM` to the typed provenance Wasm binding and binary.
Set `STARSTREAM_KRS_PARSE_IR` and `STARSTREAM_KRS_PARSE_DEFINITION` to matching artifacts emitted by the syntax parse facet.

From `semantics/starstream-krs`:

```sh
leaf=syntax/kink/wasm-upstream/shebang-origins
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 2
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
```
