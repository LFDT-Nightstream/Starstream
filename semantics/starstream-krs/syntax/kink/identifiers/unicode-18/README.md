# Unicode 18 identifiers

The syntax parser uses complete `XID_Start` and `XID_Continue` ranges from the locked `unicode-ident` crate.
Underscore is also allowed at the start, as in Chumsky's identifier parser.
The generated named lexicals live in the parse facet and their token aliases builtin `Id`.
[Unicode notice](../../../LICENSE-UNICODE) · [Crate notice](../../../LICENSE-UNICODE-IDENT-MIT)

The scanner chooses the longest token before it compares lexical precedence.
That lets `letπ` and `testπ` remain single identifiers.
At equal lengths, an exact strict keyword stays a literal and `test` keeps its existing contextual token.
The corpus checks Unicode 18 additions, initial versus continuing characters, precomposed and decomposed spellings, and supplementary-plane characters.

## Parser comparisons

The [native observations](NATIVE-RECEIPTS.json) use Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.
The [locked receipts](PROVENANCE.toml) record the 23 focused admission checks, the 16 focused AST checks and the 194 original parser comparisons on the joined scanner.
The 23 source inputs include the three exact Unicode discrepancies from the [historical identifier flow](../FLOW.toml).
The old flow and its lock retain their original observations.

KINK passes the unchanged source as Bytes through a fixture carrier.
The admission check compares the frozen native parser, the normal KRS parse CLI, and the typed Wasm parser.
The AST check compares the complete normalized native and CLI outputs on the 16 admitted inputs.
It sorts JSON object keys and encodes all resulting UTF-8 bytes as lowercase hex.
Normalization uses the spelling for the native observer's tagged `TestKeyword` token, matching how the CLI serializes that AST field.
Arrays, constructor names, scalar values, and identifier spellings all remain in the comparison.
The Wasm observer independently checks typed identifier sorts, spellings, and exact source byte slices.
Per-observer views against the transport definition are informational. The two peer checks are required.

## Running the corpus

From `semantics/starstream-krs`, the generator accepts the locked `unicode-ident` crate archive from Cargo's registry cache.
It checks the archive against the repository's Cargo.lock before reading its tables.

```sh
bun syntax/generate-identifier-lexicals.ts "$unicode_ident_archive" --check
```

Omit `--check` to regenerate the checked-in table.

Set `STARSTREAM_NATIVE_AST_ORACLE` to the frozen native AST executable and configure `STARSTREAM_KRS_PROVENANCE_BINDINGS` and `STARSTREAM_KRS_PROVENANCE_WASM`.
Set `STARSTREAM_KRS_PARSE_DEFINITION` to the K file emitted by the same syntax model the CLI observer runs.
The optional `STARSTREAM_SOURCE_MODEL` selects a different workspace containing that model.

```sh
leaf=syntax/kink/identifiers/unicode-18
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 2
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
```
