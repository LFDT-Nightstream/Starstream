# Pattern constructor source origins

Compare the written constructor identifiers of match-arm and let-binding patterns on all 40 original inputs of `starstream-to-wasm/snapshots::inputs` at Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`. Three originals contain 11 constructor paths with 22 identifier parts. The other 37 supply empty controls.

| Original | Paths | Identifier parts |
| --- | ---: | ---: |
| `inputs/let_else.star` | 1 | 2 |
| `inputs/match_expression.star` | 6 | 12 |
| `inputs/option_result.star` | 4 | 8 |

Each peer returns the written callable name and half-open UTF-8 byte range, the pattern's role and constructor form, and the spelling and range of each path component in source order. The frozen controls include a nested tuple constructor, a named record constructor, and a bare qualified variant. The claim is limited to written identifier child spans. Whole pattern envelopes, statement and block padding, scanner layout, and Wasm backend observations have separate ownership.

The native peer reads the original AST sections attested by the frozen Rust snapshot wrapper with `INSTA_UPDATE=no`. The KRS peer traverses typed parser fields from Definition IR and reads occurrence ranges through the Wasm provenance API. Both peers verify exact input bytes. [Frozen native receipt](../../../../docs/native-baseline.toml)

Set `STARSTREAM_KRS_PROVENANCE_BINDINGS` and `STARSTREAM_KRS_PROVENANCE_WASM` to the typed provenance binding and Wasm binary. Set `STARSTREAM_KRS_PARSE_IR` and `STARSTREAM_KRS_PARSE_DEFINITION` to matching artifacts emitted for `starstream-syntax:parse`. The receipt records the artifact identities used for the locked comparison.

From `semantics/starstream-krs` run the required peer comparison through the diagnostic-input carrier.

```sh
leaf=syntax/kink/wasm-upstream/pattern-constructor-origins
krs kink emit --package starstream-diagnostic-input --definition main --corpus "$leaf"
krs kink compare --package starstream-diagnostic-input --definition main --corpus "$leaf" --jobs 2 --locked
```
