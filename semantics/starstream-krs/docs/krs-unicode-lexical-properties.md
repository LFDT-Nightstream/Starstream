# Unicode character properties in KRS lexers

Starstream at `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a` admits an initial Unicode `XID_Start` character or underscore, followed by `XID_Continue` characters.
Chumsky 0.11.2 reads these properties from `unicode-ident` 1.0.27 with Unicode 18.0.0 data.
Starstream scans the full identifier and then excludes exact reserved words. [Native identifier parser](../../../starstream-compiler/src/parser/primitives.rs)

The Starstream KRS grammar currently includes the built-in ASCII `Id` in `SourceIdentifier`.
At KRS revision `69d19e5b4ad58098c3338947be32229ab6a20e2c`, the scanner cannot extend an `Id` match across the Unicode continuations in this corpus.
For `letπ`, the native parser reads one identifier and the KRS parser receives the literal token `let` where it expects an identifier. [Starstream KRS identifier terms](../syntax/src/lib.rs)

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

Reproduce the three differences with `krs kink compare --corpus syntax/kink/identifiers --locked --output text` from `semantics/starstream-krs`, using the configured native oracle. The Unicode view reports differences alongside the required acceptance and AST views. [Identifier corpus](../syntax/kink/identifiers/FLOW.toml)
