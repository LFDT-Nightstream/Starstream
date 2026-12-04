# Annotation lexical boundaries

The pinned Starstream parser consumes a generic's closing `>` and a local binding's `=` in separate grammar calls. The comparison parser consumes the contiguous operator `>=` as one terminal. Both are available in the same source file. KRS scans one longest token at each byte position before grammar ranking, so the final `>=` in `Option<i64>=value` or `Option<Option<i64>>=value` is already a comparison token when the annotation parser reaches it.

A typed Wasm probe of the emitted Starstream parser exercised the three existing annotation difference cases and 21 narrower controls. The parsers agreed on 12 admission results. Each of the remaining 12 cases reproduces one of the documented differences. The native ASTs for the compact and spaced versions of simple, nested, empty and trailing-comma generic bindings were identical. In the same batch, both parsers accepted a compact comparison and rejected a comparison with layout between `>` and `=`.

The native unit parser consumes `()` as a contiguous lexeme. Empty function formal and call argument lists use two separate delimiter recognizers and accept interior layout. The emitted KRS unit production uses `"("` and `")"` as separate terminals. The resulting KAST for the contiguous and spaced spellings is identical. A probe with the opt-in source provenance prototype distinguishes `[22, 24)` for `()` and `[22, 25)` for `( )` in the result annotation of the same function.

The minimal grammar probes both possible token-level edits. Dividing the comparison operator into two terminals admits `cmp v> =v`. Fusing the unit parentheses into a new terminal takes `()` from the scanner's two-terminal empty formal-list production, so `method()` fails where `method( )` still parses. Applying either edit to the language grammar would affect the comparison or empty-list syntax outside the selected annotation cases.

Starstream reference `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`. The relevant native productions are `starstream-compiler/src/parser/type_annotation.rs::parser`, its `type_name` helper, the variable declaration in `parser/statement.rs::statement`, and `parser/expression/comparison.rs`. KRS reference `69d19e5b4ad58098c3338947be32229ab6a20e2c`. Its in-process scanner's `crates/k-rust/src/inner/parser/scanner.rs::winner` chooses by longest match independently of the current grammar state. [Existing Starstream cases](../FLOW.toml)

## Tooling request

Provide opt-in splitting of a specified punctuation token at a concrete grammar boundary. A closing generic annotation followed by assignment needs the two source-byte occurrences `>` and `=` where the default lexer sees `>=`. Ordinary comparison productions should retain the existing atomic token. A nested annotation such as `G<G<A>>=v` must apply the split at the final `>` only. Preserve the type expression and binding constructors in KAST and the original byte ranges of the split terminals.

If Starstream chooses to require contiguous unit spelling, provide production-local adjacency across a pair of terminal occurrences. Compare the end byte of `(` with the start byte of `)` when the production constructs a unit, while permitting layout in empty formal and argument lists. This can keep both terminals in the lexer and leave the source AST constructors unchanged.

## Checker handoff

Spaced simple, nested and trailing-comma Option annotations each publish a canonical checked graph with their written type retained. Spaced `Option<>` reaches checking and reports `generic-arity`, corresponding to native E0042. The compact forms have the same native AST and checker result as their spaced counterparts.

The unit identity exposed a separate checker issue. Pinned `krs run` reports two defined states on `fn keep(value: ()) -> () { value }`. Exhaustive final search reaches one completed graph with an unreduced `TypedArgumentValue` on a Unit argument in the helper's body. The spaced-result variant has the same helper, while `fn keep(value: ()) -> () { () }` reaches a completed graph without that unresolved reference. The publication rule belongs in `typecheck/src/artifact.rs::TypedArgumentValue`.

## Unit as a generic head

The native parser applies its ordinary optional generic suffix to the sentinel name for unit. Its checker accepts `()<>` as the zero-argument unit type, gives E0042 for `()<i64>`, and reports E0011 for `()<Unknown>` because it checks argument names before arity. These observations are separate from the adjacency question. The published grammar describes the generic head as a scoped name. Keeping that rule would reject unit generic heads during parsing. Supporting the pinned native syntax would require specifying the unit head and its zero-argument arity. The language also needs to choose whether native's contiguous unit spelling takes precedence over the general rule that layout may appear between terminal tokens. [Starstream grammar](../../../../../../docs/language-spec.md#grammar)

## Reproduction

Use the typed k-rust Wasm bindings built at the specified revision. The script uses the normal `parseProgram` binding and runs the baseline and both lexical edits against ten small inputs.

```sh
export KRUST_TYPED_MODULE=/path/to/k-rust/crates/k-rust-wasm/typescript/index.ts
export KRUST_TYPED_WASM=/path/to/k-rust/crates/k-rust-wasm/generated/bindings_bg.wasm
bun reproduce.ts
```
