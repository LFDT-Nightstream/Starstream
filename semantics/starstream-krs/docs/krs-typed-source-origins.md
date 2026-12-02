# Preserve source locations when KRS parses typed inputs

Starstream's checked module graph needs real source origins for resolved import occurrences and checked calls.
Its KRS parser currently exports AST terms without source ranges. The native compiler's diagnostic snapshots retain their own locations.
The checked KRS artifact represents an unavailable origin explicitly.

The k-rust Rust parser already has `ProgramParser::parse_with_provenance`.
Expose a typed location sidecar alongside the term in KRS parse output and the Wasm binding.
Include source identity and half-open byte offsets, and associate each location with a term occurrence so equal sibling subterms remain distinguishable.
KINK should be able to project those source locations explicitly while leaving them outside existing term comparisons that only examine syntax.
On rejection, provide a structured parse diagnostic with its available location. The graph loader needs to distinguish a rejected module source from failures to build or invoke the parser.

The file grammar also needs to distinguish its declaration list from skipped layout at its boundaries.
At the pinned Starstream revision, the parser accepts zero-byte input and a newline-terminated shebang alone. It rejects layout-only input, trailing layout after a shebang with no declarations, and a shebang after leading layout.
KRS currently elides layout before matching the declaration list. A parser-facing source envelope should retain the input extent and the ranges of the first token and any shebang so these conditions can be checked against the original bytes.

The shared Starstream fixture has nested calls in `work(next(seed)) + 1` and a separate incompatible argument in `work(true)`.
Those cases can exercise the location sidecar without extending the AST vocabulary with lexer metadata.

## Scanner layout occurrences

Include ordered layout occurrences in the typed source sidecar.
Each occurrence needs the chosen layout production or default layout kind, the existing source identity, and half-open byte offsets.
Use the layout matches consumed by the scanner for the parse.
Expose available occurrences on parse failures as well as successes.
Keep the normalized AST and its existing KINK projections independent of the sidecar.

At the pinned k-rust revision, `Layout::longest_match` keeps the end offset of the winning layout match.
`ScanWinner::Layout` has no layout production identity.
`Grammar::canonical_position` advances past layout, and the typed Wasm `ParsedProgram` contains the KAST and diagnostics.
Term provenance alone cannot distinguish matches inside a skipped layout region.

Starstream's original comment assertions examine exact byte slices and their comment prefix.
The native program parser's comment map reports the same slices in the existing comment-before-contract fixtures.
The doc comment occupies bytes `[0, 26)` and the ordinary comment occupies bytes `[0, 19)`.
Both slices include the LF terminator.
K's default line-comment layout leaves line terminators in separate whitespace matches.
For these LF-only fixtures, the Starstream projection can extend a line-comment range over its immediately following LF occurrence.
The broader lexical policy needs a Starstream layout production that treats LF as the line-comment terminator, including when other line-ending code points appear in the comment.
Starstream can slice the original UTF-8 bytes using those ranges and classify the observed `///` prefix.
This projection uses scanner decisions from the typed API.

A required KINK comment projection can compare the observed range, text and triple-slash prefix with the native comment map.
The existing AST view continues to compare the following contract declaration.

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
