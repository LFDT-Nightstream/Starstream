# Source-specific quoted string scanning

The Starstream parser should select its quoted source string grammar while continuing to publish decoded K `String` values.
Test descriptions and quoted import paths use the same source grammar.
The scanner must preserve raw LF, CRLF and CR inside those strings and reject escapes outside the five supported by the frozen native parser.
Standard K string syntax still applies to rule text and typed data.

At k-rust `69d19e5b`, the builtin `String` recognizer excludes raw CR and LF and accepts extra escapes.
The token alias API can extend user-level token sorts and builtin `Id`.
It cannot provide a source-specific recognizer for builtin `String` in the existing grammar.
Decoded AST values of the raw and escaped spellings can be identical, so a check on the decoded value loses the lexical distinction.

The [locked quoted-source corpus](../syntax/kink/quoted-line-endings/README.md) has eight exact raw and escaped pairs whose native ASTs are identical.
It also includes the native refusals for a test-description `\f` escape and an import-path `\u0041` escape and a control with CRLF between tokens.
A source recognizer or a typed source-token decoder should be able to match those ten admission observations and preserve the eight raw decoded values, including their original line-ending bytes.
Import target resolution is outside this scanner request.

## Source-only token alternative at the pinned revision

The pinned typed Wasm parser can keep both the custom source token and builtin `String` in the same definition.
The following minimal definition compiled with the standard prelude. The rule-side `String` accepts the builtin Unicode escape.

```k
module SOURCE-STRING-PROBE
  imports STRING
  syntax SourceString ::= r"[\"]([^\"\\\\]|\\\\[\"\\\\nrt])*[\"]" [token]
  syntax Sentence ::= "source" SourceString [symbol(sourceString)]
                    | "decoded" "(" String ")" [symbol(decoded), internal]
  configuration <k> $PGM:Sentence </k>
  rule <k> source _S:SourceString => decoded("a\u0041") </k>
endmodule
```

Parsing `source "…"` at sort `Sentence` selected the custom token for plain content, escaped LF and literal LF, CRLF and CR. It refused the source escapes `\f` and `\u0041`.
The typed token retains the quotes and the original spelling, so a source elaborator must decode exactly the five supported escapes before publishing the existing AST field.
The Starstream integration should check both source consumers and preserve normalized import and test declarations before relying on this path.

The joined Starstream decoder agrees with the frozen parser on all 25 existing admissions, 18 normalized ASTs and eight retained native snapshots.
Two additional Unicode controls produce identical normalized ASTs through the direct parser entry points.
The current KINK trusted `String` codec refuses non-ASCII strings in final configurations, so the joined KINK comparison observes the quoted value as UTF-8 bytes. [UTF-8 cases](../syntax/kink/quoted-line-endings/utf8/README.md)
