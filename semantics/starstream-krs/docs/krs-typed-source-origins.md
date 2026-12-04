# Preserve source locations when KRS parses typed inputs

Starstream's checked module graph needs real source origins for resolved import occurrences and checked calls.
The default parse output exports AST terms without source ranges. The native compiler's diagnostic snapshots retain their own locations.
The checked KRS artifact represents an unavailable origin explicitly. A syntax adapter can request operand and script identifier ranges through the pinned Rust parser API.

## Checker attribution

The graph checker accepts a typed source-expression annotation with a module ID and half-open byte range.
Negation planning keeps the operand origin separately from the inferred integer width and type-variable supply.
The constraint-time and post-inference unsigned checks attach that origin to the structured problem.
The module graph publishes the same ordered diagnostic and reason, with its primary origin when supplied.
Successful checking emits the ordinary typed artifact.
[Direct graph corpus](../typecheck/kink/source-origins/FLOW.toml)

For bare identifier tail expressions, the typed parser bridge records the read occurrence.
When that lookup produces `unbound-name`, the checker attributes the problem to the read's module and range.
KINK compares the exact primary label in the original `utxo_storage_err.star` and in a control with two reads of the same spelling. [Pinned source labels](../typecheck/kink/source-origins/source-comparison/README.md)

For ABI conformance, the parser retains the implementation method name and ABI operand origins.
The checker compares the ordered implementation against the resolved ABI signatures and attributes failures to the relevant method or operand.
The resolved ABI declaration ID and method name identify a related declaration label even when two ABIs use the same method name. [Pinned ABI source labels](../typecheck/kink/source-origins/abi-conformance/README.md)

The direct graph corpus uses terms from the provenance prototype. The source-level corpus uses the pinned Rust API to exercise both implementations on the original files.

## Source comparison at the pin

The syntax adapter receives the current parse facet as typed Definition IR.
It finds the negation and location constructors by their Rust identities, calls `ProgramParser::parse_with_provenance`, and supplies the decorated typed term through `ConfigurationAssembler::program_term`.
The existing `ProgramOf` equations normalize the program. The resulting AST enters the ordinary workspace loader through a supplied parser callback.

KINK compares the original diagnostic from source end to end. Both peers select bytes `[28, 29)` in `helpers/negate.star` and slice `1`.
The unsigned identifier control records a separate open trailing-space discrepancy. [Pinned source comparison](../typecheck/kink/source-origins/source-comparison/README.md)

The adapter also reads the script declaration grammar's `name` field from the parsed term.
The ABI observer uses each diagnostic's module and declaration name to resolve its primary byte range.
The original wide script selects bytes `[37, 41)` in `helpers/wide.star`. [Pinned ABI comparison](../emit-wasm/kink/script-abi/README.md)

For a located call, the checker records the argument's range, the resolved callable and the one-based parameter position when argument checking fails.
The parser records formal type occurrences by declaration. The observer joins a diagnostic's resolved declaration and position to that source data.
The original cross-file case points to `5` in `main.star` at `[103, 104)` and to `bool` in `helpers/flags.star` at `[145, 149)`. [Pinned diagnostic comparison](../typecheck/kink/source-origins/source-comparison/README.md)

## Requests for k-rust

Expose the existing typed parser provenance on the Wasm parse API and allow typed KAST as a KRS configuration input.
These capabilities let Starstream normalize, annotate, and execute one parser result with its original occurrence paths.
The parser request needs a program source identifier distinct from the name of the definition.
The located response contains the ordinary presented KAST and a sidecar of child paths and half-open UTF-8 byte ranges.
An invalid program returns a structured parse refusal and its available location.
Typed KAST input uses the definition's declared input sort and applies the same checks as a text or structured value input.
KINK should admit the same typed KAST input through cases and implementation requests.

The existing probes cover the exact multifile unsigned-negation operand, repeated equal literals after multibyte text, and rejection at a malformed semicolon.
The typed normalization must preserve the ordinary AST, rebase the declaration-list child paths, and preserve the path for each distinct repeated term.

## Wasm prototype at the pinned revision

A prototype against k-rust `69d19e5b4ad58098c3338947be32229ab6a20e2c` adds `parseProgramWithProvenance` as an opt-in Wasm API.
Its success result preserves the current presented KAST and adds `{ sourceName, byteLength, occurrences }`. Each occurrence contains a zero-based KAST child path and the fields `startByte` and `endByte`.
On source parse refusal it returns a diagnostic kind, message, and available range. Definition loading and invocation failures retain their existing exception behavior.

The prototype built for `wasm32-unknown-unknown`, passed 28 native binding tests and the TypeScript check, and ran the rebuilt Wasm in Bun.
It located the original unsigned operand at `[28, 29)`, distinguished repeated equal terms after multibyte text, and reported the malformed semicolon at `[25, 26)`.
The patch digest is `56b9e98f1a91ded0b45676ea43b8693a005c33c6c1c23e81f3d6370c36bd45e4`.
The Starstream workspace still uses the pinned dependency.

## Nested typed input in a checked graph

The exact 256-arm `u8` fixture builds a recursive source list inside one module of a checked graph request.
At the pinned k-rust revision, `json_document` in `krs/crates/krs-exec/src/inputs.rs` rejects the inline request at the JSON nesting limit before typed graph decoding.
The whole-input `$text-file` form can parse standalone source, and the same form is refused at the nested module source field.

The checked graph adapter uses the pinned `$data-file` encoding at typed MatchArms tail positions.
Each fragment is parsed separately and decoded at the expected list type.
The graph initializer receives the same source terms, module identity, entries and imports.
The [exact graph comparison](../typecheck/kink/match-enum-tuple-payload/graph-large/README.md) observes the module diagnostic with the independently pinned native checker.

This codec is specific to long match-arm lists.
Other deeply nested input structures still depend on the host JSON decoder and may warrant a general typed ingress.

## Checked graph handoff prototype

The follow-up prototype feeds the Wasm parser's typed KAST into the existing k-rust configuration assembler as a whole `$kast` input.
The Starstream syntax facet runs `ProgramOf` and publishes a path rebase plan derived from the typed declaration-list and shebang constructors.
The Bun loader applies the plan and retains a per-module origin sidecar through module discovery.
The ordinary and provenance-aware loaders returned identical typed graphs for both original diagnostic workspaces.

| Source occurrence | Normalized path | Byte range |
| --- | --- | --- |
| `helpers/negate.star` operand `1` | `[2, 0]` | `[28, 29)` |
| `cross_file_argument_label/main.star` import path | `[1, 0, 1]` | `[38, 60)` |
| `cross_file_argument_label/main.star` argument `5` | `[1, 1, 2, 1]` | `[103, 104)` |

Repeated equal UTF-8 terms retain separate paths with and without a shebang. Empty and shebang-only source normalize to an empty program.
The located loader preserves the malformed input's range.
The k-rust typed ingress patch digest is `c550dc7ba47c4da8c6f0a39bb5f6f5bd2389dcd3e6da69271d8a15ebcfcf2fd8`.
The Starstream normalization patch digest is `3818e7c1d6191673941dce64f5d0d876b47ba6c5d2956f552e1851df3bf2c46c`.
These scratch results exercise the Wasm-facing route. The checked-in Rust route supplies negation operand locations at the pinned revision. Scanner layout and general occurrence sidecars remain separate API work.

## Source origin requirements

The k-rust Rust parser already has `ProgramParser::parse_with_provenance`.
Expose a typed location sidecar alongside the term in KRS parse output and the Wasm binding.
Include source identity and half-open byte offsets, and associate each location with a term occurrence so equal sibling subterms remain distinguishable.
KINK should be able to project those source locations explicitly while leaving them outside existing term comparisons that only examine syntax.
On rejection, provide a structured parse diagnostic with its available location. The graph loader needs to distinguish a rejected module source from failures to build or invoke the parser.

The file grammar also needs to distinguish its declaration list from skipped layout at its boundaries.
At the pinned Starstream revision, the parser accepts zero-byte input and a newline-terminated shebang alone. It rejects layout-only input, trailing layout after a shebang with no declarations, and a shebang after leading layout.
The current KRS parse facet receives `SourceFile` after scanner layout is discarded.
For `#!starstream\n` and `#!starstream\n `, it receives the same raw KAST and the same term ranges. Only the input byte extent differs.
The same holds for zero-byte input and a whitespace-only input, with the empty declaration list at `[0, 0)`.
The existing K regex `^` anchor permits a shebang at the start of any line, including after a leading LF. The native check requires byte zero.

### File-envelope admission at the common source boundary

Give definitions an opt-in way to bind exact source extent and designated parser-owned occurrence ranges alongside the typed program input.
Apply that binding before parse normalization on the ordinary KRS file, KINK program admission and typed Wasm paths.
Every text input should provide its own UTF-8 byte extent and the range of the same parser-selected field.
A structured handoff that carries an already admitted source term can preserve that decision. An unlocated term carries no source admission claim.

For Starstream, the typed inputs are the raw `SourceFile`, the source byte length and the range of its shebang token when present.
A shebang begins at byte zero.
An empty list of declarations is admitted when the source is empty or the shebang token accounts for the entire source.
A nonempty declaration list keeps normal layout before and after declarations.
The typed Wasm provenance prototype supplies enough facts to reproduce all 19 native verdicts on the joined Unicode grammar, including 11 raw parse disagreements.
Seven admitted and refused pairs have identical parsed terms and term occurrence ranges.
The additional nonbreaking-space-only input makes source extent relevant even with the joined Unicode layout.
Select the optional token by the typed `File::WithShebang.shebang` field and bind its range and the byte extent from the same input before normalization.
A shared parser-boundary binding is needed for the normal source facet and all its consumers. [Frozen source admission receipt](../syntax/kink/wasm-upstream/shebang-origins/SOURCE-ADMISSION-RECEIPT.json)
Layout production identities and skipped comment ranges remain separate capabilities.

The shared Starstream fixture has nested calls in `work(next(seed)) + 1` and a separate incompatible argument in `work(true)`.
Those cases can exercise the location sidecar without extending the AST vocabulary with lexer metadata.

## Scanner layout occurrences

Include ordered layout occurrences in the typed source sidecar.
Each occurrence needs the chosen layout production or default layout kind, the existing source identity, and half-open byte offsets.
Use the layout matches consumed by the scanner for the parse.
Expose available occurrences on parse failures as well as successes, including sources containing only layout and matches ending at EOF.
Keep the normalized AST and its existing KINK projections independent of the sidecar.

At the pinned k-rust revision, `Layout::longest_match` keeps the end offset of the winning layout match.
`ScanWinner::Layout` has no layout production identity.
`Grammar::canonical_position` advances past layout, and the typed Wasm `ParsedProgram` contains the KAST and diagnostics.
Term provenance alone cannot distinguish matches inside a skipped layout region.

At Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`, the original selectors `parser::comment::tests::comment_span_includes_full_text` and `parser::comment::tests::regular_comment_does_not_start_with_triple_slash` both pass.
Each asserts direct comment parser admission and classifies the input slice selected by the parser's span using the triple-slash prefix.
The native comment map provides the range and full slice as an additional observation.
The native program parser's comment map reports the same slices in the existing comment-before-contract fixtures.
The doc comment occupies bytes `[0, 26)` and the ordinary comment occupies bytes `[0, 19)`.
Both slices include the LF terminator.
For each exact comment-only source, pinned KRS returns the same empty KAST and root range as equal-length whitespace.
Adding `contract;` to both variants also gives identical term paths and ranges.
The frozen native whole-file parser rejects both comment-only sources, while its isolated comment parser accepts them.
K's default line-comment layout leaves line terminators in separate whitespace matches.
For these LF-only fixtures, the Starstream projection can extend a line-comment range over its immediately following LF occurrence.
The broader lexical policy needs a Starstream layout production that treats LF as the line-comment terminator, including when other line-ending code points appear in the comment.
Starstream can slice the original UTF-8 bytes using those ranges and classify the observed `///` prefix.
This projection uses scanner decisions from the typed API.
The compatibility decision for other terminators has a separate scope. [Line comment termination](open-language-decisions.md#which-line-breaks-end-a-line-comment)

A required KINK comment projection can compare the observed range, text and triple-slash prefix with the native comment map.
The existing AST view continues to compare the following contract declaration.

### Method heads and yield expressions

The Starstream parser exposes the field-selection child of a postfix call and the yield-expression child of an expression statement before typed elaboration publishes the canonical method and yield constructors.
The compound observer uses typed IR field roles to project all 18 original method heads and ten original standalone yield expressions.
Receiver and member names and present yield ABI names retain their individual ranges. [Method and yield ranges](../syntax/kink/wasm-upstream/expression-locations/compound/method-yield-core/README.md) · [Direct expression fields](../syntax/kink/wasm-upstream/expression-locations/direct-fields/README.md)

The frozen native parser includes a space after the member in the head range of `x.method ()`.
A grouped method control exposes a distinct KRS field-access term at the exact native range.
Similarly, the native expression range of a yield followed by a space includes that space and ends before the semicolon, while the KRS statement spans the semicolon.
A yield in a binding initializer exposes a distinct yield-expression term.

The typed children end at the final syntax token.
Native-compatible padded ranges need the scanner's selected trailing layout occurrences and the Starstream rule associating layout with the child.

### Declaration envelopes

The Starstream parser at `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a` includes the whitespace consumed by the padded closing brace in callable and ABI declaration spans.
The declaration span is assigned before the wrapper collects trailing comments.
KRS syntactic occurrence ranges end at the final token. [Native block parser](../../../starstream-compiler/src/parser/statement.rs#L15) · [ABI parser](../../../starstream-compiler/src/parser/definition/abi.rs#L26) · [Comment wrapper](../../../starstream-compiler/src/parser/mod.rs#L116)

Two equal-length pairs isolate the required information. Each begins with the 18-byte source `fn a() { return; }`. The inter-declaration pair then has either seven spaces or a space followed by `/*x*/` and a space before `abi B { fn act(); }`. The end-of-input pair has either six spaces or a space followed by `//eof`.

| Layout after the first declaration | Native range of `a` | KRS syntactic range of `a` |
| --- | --- | --- |
| Seven spaces before the next declaration | `[0, 25)` | `[0, 18)` |
| Space, block comment, space before the next declaration | `[0, 19)` | `[0, 18)` |
| Six spaces at EOF | `[0, 24)` | `[0, 18)` |
| Space and line comment at EOF | `[0, 19)` | `[0, 18)` |

Each pair has identical KRS KAST and typed occurrence paths and byte ranges. The native comment map independently records each comment at `[19, 24)`.
Use the ordered layout winners with their production identities or default kinds to derive a separate native-compatible declaration envelope. Extend from the final syntactic token through contiguous whitespace-only layout, stopping before a comment, another token, or EOF. Keep the core syntactic range and comments in their existing projections.
The whitespace policy is a separate compatibility requirement. For example, Starstream accepts and pads U+00A0 after the brace, while the pinned KRS default scanner refuses it.

## Occurrence alignment and the unsigned-negation control

At k-rust `69d19e5b4ad58098c3338947be32229ab6a20e2c`, `ProgramParser::parse_with_provenance` returns typed occurrences with `TermMetadata.span`.
Each `TermSpan` contains a `SourceId` and half-open UTF-8 byte offsets.
`ProgramParser::present` preserves occurrence paths and their metadata while removing inferred sort parameters.
Its KAST JSON is byte-identical to ordinary presentation on the controls below.
KAST serialization omits term metadata, and the stable Wasm `parseProgram` returns text, KAST and diagnostics with no occurrence sidecar. Its `sourceName` names the definition, so a provenance request needs a distinct program source identifier.

Use a zero-based child path in the returned KAST as the occurrence key, local to the identified source.
Index constructor arguments or sequence items in their emitted order.
Equal subterms keep separate paths.
Include the source identifier and byte length with the sidecar and preserve a structured parse error with its available range.
For example, Rust reports the unexpected semicolon at `[25, 26)` for `fn broken() -> i64 { 1 + ; }`.

| Source | Raw KAST occurrence path | UTF-8 bytes |
| --- | --- | --- |
| Original `helpers/negate.star` unary expression | `[0, 2]` | `[27, 29)` for `-1` |
| Original `helpers/negate.star` operand | `[0, 2, 0]` | `[28, 29)` for `1` |
| First operand in `// café 😀\nfn twins() -> (u8, u8) { (-1, -1) }\n` | `[0, 2, 0, 0]` | `[41, 42)` |
| Second operand in the same source | `[0, 2, 1, 0]` | `[45, 46)` |

The ordinary syntax already parses a distinct `exprNegate` and unsigned `Int` operand.
The existing grammar attribute `[locations]` produces explicit `#location` terms with line and column fields and `-` as the filename for unnamed input.
The control importing `K-LOCATIONS` also brings `INT-SYNTAX` into scope, so its `-1` becomes a signed token under the location wrapper.
Keep location transport in the sidecar so grammar and KAST retain their ordinary shapes.

Rebase occurrence paths during syntax normalization.
For this single declaration, `ProgramOf` removes the parser's declaration-list wrapper and maps operand path `[0, 2, 0]` to `[2, 0]` in the source graph.
Pass the resulting per-module occurrence map with the source artifact.
During planning, retain the operand's origin on the negation check, using the source occurrence cursor independently of the checker type-variable supply.
Both the constraint check and the post-inference width check should propagate the selected primary `Origin::Span` through the body and module diagnostic.
The current module-recovery comparison covers the helper path and diagnostic family. Propagating its primary source range lets KINK also compare the exact slice.
The same sidecar leaves the existing syntax and checked-graph projections available.

Both pinned native comment assertions pass. The two KRS comment controls produce only the following contract occurrence and its declaration-list nodes.
Their contract ranges start at byte 26 and byte 19 respectively.
A term gap reveals skipped bytes without providing a scanner match or its identity.

### Reproduce the typed parser boundary

Save the Rust code below as `probe.rs` in a temporary directory. Point `STARSTREAM_DIR` to the Starstream checkout and `K_RUST_RLIB` to the built pinned `libk_rust-*.rlib` in its Cargo dependency directory. Use the Rust toolchain that built that library. The pinned checkout used Rust 1.99.1.

```rust
use k_rust::{builtin::embedded, inner::ProgramParser, kast::{Sort, Term}};
use k_rust::outer::{LoadOptions, ResolvedSource, load_with_options};
use k_rust::provenance::SourceId;

fn at<'a>(mut term: &'a Term, path: &[usize]) -> &'a Term {
    for index in path {
        let Term::Apply { arguments, .. } = term.unannotated() else { panic!("apply") };
        term = &arguments[*index];
    }
    term
}

fn main() -> Result<(), Box<dyn std::error::Error>> {
    let module = "STARSTREAM-SYNTAX-TERMS-SYNTAX";
    let mut resolve = |_: &str, path: &str| embedded(path).ok_or_else(|| path.to_owned());
    let loaded = load_with_options(
        ResolvedSource::new("definition.k", std::fs::read_to_string("definition.k")?),
        module, &mut resolve,
        &LoadOptions { implicit_sources: vec![embedded("prelude.md").unwrap()], ..Default::default() },
    )?;
    let parser = ProgramParser::from_resolved(loaded.resolved(), module)?;
    let sort = Sort::new("SourceFile");
    let helper = std::fs::read_to_string("negate.star")?;
    let with_ranges = parser.parse_with_provenance(&sort, &helper, SourceId(37))?;
    let range = at(with_ranges.typed_term(), &[0, 2, 0]).metadata().unwrap().span.unwrap();
    assert_eq!((range.source, range.start, range.end), (SourceId(37), 28, 29));
    assert_eq!(&helper[range.start..range.end], "1");
    assert_eq!(
        parser.present(with_ranges).to_kast_json()?,
        parser.parse_for_presentation(&sort, &helper)?.to_kast_json()?,
    );
    Ok(())
}
```

The Bun command stages the exact helper bytes and the emitted parser definition, then runs the probe against the local typed Rust library.
Emit the `syntax/kink/public-locals` parser definition with KRS if it is absent.

```sh
bun -e '
const repo = Bun.env.STARSTREAM_DIR;
const rlib = Bun.env.K_RUST_RLIB;
await Bun.write("negate.star", Bun.file(repo + "/starstream-to-wasm/tests/multifile/helper_type_error/helpers/negate.star"));
await Bun.write("definition.k", Bun.file(repo + "/semantics/starstream-krs/syntax/kink/public-locals/definition.k"));
const deps = rlib.slice(0, rlib.lastIndexOf("/"));
const compile = Bun.spawnSync(["rustc", "+1.99.1", "--edition", "2024", "probe.rs",
  "-L", "dependency=" + deps, "--extern", "k_rust=" + rlib, "-o", "probe"]);
if (compile.exitCode !== 0) throw Error(compile.stderr.toString());
const run = Bun.spawnSync(["./probe"], { stdout: "inherit", stderr: "inherit" });
if (run.exitCode !== 0) throw Error("Provenance probe failed");
'
```
