# Import source syntax

The import corpus covers empty selections for paths, WIT packages, and WIT interfaces.
It also compares package selections, interface namespace bindings, and malformed selections.
The parse comparisons observe these forms before module resolution.
The native parser clones the imported identifier when its alias is omitted.
The AST adapter compares the two identifier spans so `same as same` remains an explicit alias next to a bare `same`. [Native import parser](../../../../../starstream-compiler/src/parser/definition/import.rs) · [Native AST adapter](../native-ast.rs)

The AST view compares decoded quoted paths using backslash, quote, tab, newline, and carriage return escapes.
Quoted comment markers remain in the path.
The source cases retain the literal spellings.
One unknown escape and an unclosed path are rejected by both parsers. [Native string literal parser](../../../../../starstream-compiler/src/parser/primitives.rs)

| Source spelling | Pinned native | KRS built-in string token |
| --- | --- | --- |
| Form feed escape `\f` | Rejected | Accepted |
| Unicode escape `\u0041` | Rejected | Accepted |
| A literal newline inside the quotes | Accepted | Rejected |

The KRS program grammar uses the built-in K `String` recognizer, which admits extra escapes and excludes literal newlines before the import production sees the path.
The token alias API can add productions to user token sorts and the built-in `Id`.
It has no source-only replacement for the built-in `String` recognizer.
Validation on the decoded AST value cannot recover whether a character was literal or escaped.
A source-level policy needs to select Starstream's recognizer during program scanning while keeping the decoded `String` sort and the standard K string syntax for rule text and typed data.
The typed source observation can retain the original literal and its span. [Typed source observation request](../../../docs/krs-typed-source-origins.md)

## Import mutation and coverage batch

Four existing path, interface, and explicit alias sources killed four of the five selected grammar edits.
The package namespace separator edit survived its separate run against the original 21 sources.
Seeded coverage search confirmed the exact upstream `import context from starstream:std;` source.
It reaches the missing package namespace declaration constructor and kills the survivor.
The original comparator still records all three path-string lexer differences and agrees on all six shared parse negatives. [Native upstream case](../../../../../starstream-compiler/src/parser/definition/import.rs#L92) · [Batch evidence](evidence.toml)

The corpus now has 19 matching acceptance decisions and 13 matching ASTs.
Tier-1 coverage increased from twelve to thirteen obligations.
Execution-derived coverage still lists the nested alias constructor as unreached.
The claimed AST pattern confirms the explicit identity alias followed by the same bare name.
The parser exports the declaration as a term and the parser execution rules assemble declarations without visiting their nested import items. [AST patterns](PATTERNS.toml) · [Parser export rules](../../src/parse.rs#L24) · [Corpus lock](kink.lock)

Run from `semantics/starstream-krs/` after building the native parser observer.

```sh
bun progress.ts run syntax syntax/kink/imports compare --locked
bun progress.ts run syntax syntax/kink/imports run --locked
bun progress.ts run syntax syntax/kink/imports coverage --locked
bun progress.ts run syntax syntax/kink/imports query --verify --locked
krs kink fuzz --corpus syntax/kink/imports --template package-namespace-import --cover syntax:crate::imports::ModuleDeclaration::ImportWitPackageNamespace --seed 0 --cases 2 --locked
krs kink run --corpus syntax/kink/imports --full --program import-path-identical-alias-and-bare-name --program import-interface-identical-alias-trailing --program import-empty-path-selection --program import-wit-interface-namespace
```
