# Unicode character properties in KRS lexers

Starstream at `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a` admits an initial Unicode `XID_Start` character or underscore, followed by `XID_Continue` characters.
Chumsky 0.11.2 reads these properties from `unicode-ident` 1.0.27 with Unicode 18.0.0 data.
Starstream scans the full identifier and then excludes exact reserved words. [Native identifier parser](../../../starstream-compiler/src/parser/primitives.rs)

## Original ASCII identifier evidence

The original Starstream KRS grammar used the built-in ASCII `Id` scanner in `SourceIdentifier`.
For `letπ`, the native parser read one identifier while that KRS grammar received the literal token `let` where it expected an identifier.
The original flow and lock preserve these observations. [Original identifier evidence](../syntax/kink/identifiers/evidence.toml)

| Case | Native AST names | KRS diagnostic |
| --- | --- | --- |
| `unicode-start` | `Élan`, `变量` | Scanner rejects `É` at line 1, column 4. |
| `unicode-continuation` | `a𐐀`, `naḿ` | Scanner rejects `𐐀` at line 1, column 5. |
| `unicode-after-keyword-prefix` | `function`, `letπ` | Parser rejects literal `let` at line 1, column 13. |

The native parser preserves the literal code points, including the combining mark in `naḿ`.
Both parsers reject `let` as a function name, an initial combining mark, and emoji. Both accept the otherwise similar ASCII identifiers. [Pinned observations](../syntax/kink/identifiers/evidence.toml)

Add opt-in access to versioned Unicode character properties in KRS token regexes and named lexical definitions.
This should allow one lexical declaration to represent the native Starstream identifier class. For example, a property-aware token could use `[_\p{XID_Start}][\p{XID_Continue}]*`.
The chosen Unicode version and resolved character classes should be common to native and Wasm program parsers.
Use longest-match tokenization for `letπ`, keep the literal token `let` for the exact spelling, and preserve the scanned identifier spelling in the parsed artifact.
The built-in ASCII `Id` is the default for existing definitions.

The property syntax currently reaches native preparation and fails with `Unknown escape '\p'`.
The escape parser in `crates/k-rust-regex/src/lib.rs` rejects ASCII-letter escapes other than `\n`, `\r`, and `\t`.
This is independent of Starstream's use of `Id`.

To reproduce the scanner path in KRS, use a token `Name` in a production `declare {name}`, alongside a separate literal production `let`. The token below matches the observed witness characters explicitly.

```rust
#[k::token(regex = r"[a-zA-Z_É变量π𐐀][a-zA-Z_0-9É变量π𐐀́]*")]
pub struct Name(pub String);
```

`krs check` accepts this declaration.
`krs parse --output program` preserves `Élan`, `变量`, `a𐐀`, `naḿ`, `letπ`, and `_value9` in `declare` statements.
It refuses the exact `let` literal and the two invalid starts when an identifier is required.
Replacing the regex with `[_\p{XID_Start}][\p{XID_Continue}]*` reproduces the native-preparation diagnostic.
Explicit ranges show that the lexer can represent the characters and that its longest-match handling covers the keyword prefix. Unicode property lookup is the missing compact authoring facility.

The prior ASCII definition is required to replay the historical differences.
The Unicode 18 leaf carries the three exact sources forward for comparison on the current definition. [Identifier corpus](../syntax/kink/identifiers/unicode-18/README.md)

## Typed Wasm recheck at the completion pin

Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a` retains the identifier production and Unicode 18.0.0 dependency.
The typed Wasm parser based on the same KRS pin refuses the property escape in a direct token regex and in a named lexical fragment.
Both report `Unknown escape '\p'` during definition preparation.

The source grammar uses a token alias to builtin `Id` and complete generated Unicode 18 ranges.
The generator takes `unicode-ident` 1.0.27 from the Cargo-locked archive and verifies its checksum.
An independent verifier compared the generated start and continuation classifications across all 1,112,064 Unicode scalar values.
A preliminary finite control compared 23 acceptance cases with the frozen compiler.
It preserves the original code points and byte ranges of 17 Unicode identifier occurrences.
Exact `let` remains reserved, `letπ` and `testπ` are full identifiers, and the existing contextual `test` token keeps its lexical role.
Precomposed `é` and decomposed `é` remain distinct spellings.
U+00B7 is admissible in `a·` and inadmissible at the start of `·a`, and U+037A is Alphabetic but inadmissible at identifier start.

The pinned KINK trusted codec refuses direct Unicode values of sort `Id`.
The current corpus hands the unchanged input bytes to the normal CLI, the native parser and the typed Wasm parser.
It compares admission across the three parsers and uses reversible UTF-8 hex for the full normalized CLI and native ASTs.
The Wasm observer also checks token sorts and source byte slices. [Unicode 18 comparison](../syntax/kink/identifiers/unicode-18/README.md)

An opt-in property feature would resolve versioned `XID_Start` and `XID_Continue` consistently for token regexes and named lexical definitions in the native and Wasm scanner paths.
The emitted or configured lexer should identify the Unicode data version.
Starstream could use `[_\p{XID_Start}][\p{XID_Continue}]*` in the current alias and retain the existing `Id` term and lexical ranking.
