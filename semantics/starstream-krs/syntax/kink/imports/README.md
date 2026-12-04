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

The parser uses a Starstream quoted-source token for paths and passes the decoded string to the canonical import declaration.
The original form-feed and Unicode escape cases now reject.
The original literal-LF case now accepts and its decoded AST agrees with native.
The raw path token and its byte span remain available before elaboration. [Quoted-source cases](../quoted-line-endings/)

## Import mutation and coverage batch

Four existing path, interface, and explicit alias sources killed four of the five selected grammar edits.
The package namespace separator edit survived its separate run against the original 21 sources.
Seeded coverage search confirmed the exact upstream `import context from starstream:std;` source.
It reaches the missing package namespace declaration constructor and kills the survivor.
That original comparison predates the Starstream quoted-source token. [Native upstream case](../../../../../starstream-compiler/src/parser/definition/import.rs#L92) · [Batch evidence](evidence.toml)

The quoted-source replay agrees on all 22 admission decisions and 14 canonical ASTs.
The two AST patterns hold and all five grammar mutations are killed.
The identity-alias pattern checks the canonical import term.
The empty path-selection mutation selects the source production for that term. [AST patterns](PATTERNS.toml) · [Corpus lock](kink.lock)

Run from `semantics/starstream-krs/` after building the native parser observer.

```sh
bun progress.ts run syntax syntax/kink/imports compare --locked
bun progress.ts run syntax syntax/kink/imports run --locked
bun progress.ts run syntax syntax/kink/imports coverage --locked
bun progress.ts run syntax syntax/kink/imports query --verify --locked
krs kink fuzz --corpus syntax/kink/imports --template package-namespace-import --cover syntax:crate::imports::ModuleDeclaration::ImportWitPackageNamespace --seed 0 --cases 2 --locked
krs kink run --corpus syntax/kink/imports --full --program import-path-identical-alias-and-bare-name --program import-interface-identical-alias-trailing --program import-empty-path-selection --program import-wit-interface-namespace
```
