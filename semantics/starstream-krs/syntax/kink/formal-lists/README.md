# Formal lists and comment placement

The required acceptance view compares malformed formal lists, declaration-boundary comments, and unterminated or nested-looking block comments.
The AST view preserves both parameter entries when they repeat a name, the declarations around comments, and comment markers inside a quoted test description.
The native parser collects parameters into a vector in source order. [Native formal parser](../../../../../starstream-compiler/src/parser/definition/function.rs#L10)

The parser at Starstream revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a` rejects comments inside formal lists.
The ten reported differences cover comment-only lists, individual formal tokens, separators, and the closing delimiter.
The original Tree-sitter `comments` case remains in its upstream corpus and reproduces this disagreement.
Its block comment sits between the script's formal-list delimiters.
The language specification permits comments between terminal tokens. [Original Tree-sitter case](../../../../../tree-sitter-starstream/test/corpus/comments.txt) · [Language specification](../../../../../docs/language-spec.md#comments-and-whitespace)

All ten formal-list differences and the original Tree-sitter input have pinned rejection snapshots and independent KRS AST claims. Six comment-erased controls agree on the normalized AST. [Paired parser evidence](comment-placement/README.md)

KRS recognizes line and block comments as default layout.
The scanner consumes those ranges before the formal-list productions match, so the grammar receives the same terminals for a comment and whitespace in the same gap.
Source-level comment placement and exact spans need the original skipped ranges.
A typed source observation should expose each skipped line or block comment with its byte span, along with boundaries between parsed tokens.
Those ranges can support a native-compatibility check once the intended policy is decided, and also preserve doc-comment text and classification beyond the AST.
The AST stays a projection of declarations and expressions. [Typed source observation request](../../../docs/krs-typed-source-origins.md)

## Formal-list mutation batch

The initial batch tested five written grammar edits against the existing 26 sources.
The duplicate-name source caught the changes to the private type colon and the separator between private formals.
The saved private trailing comma killer is the source with a trailing comment.
A targeted run also kills that mutation with the native-matched trailing private formal reused from the language corpus. [Reused program](../language/FLOW.toml) · [Mutations](MUTATIONS.toml)

The two initial survivors change the comma after a private formal before a public one and the comma after the last public formal.
Seeded KINK search confirmed one source with private, public, private, and public formals in that order and a trailing comma.
That source kills both survivors and matches the native AST.
The final comparison also preserves the eleven shared parse rejections and the ten recorded comment-placement differences.
Tier-1 coverage rose from ten to twelve obligations through the two newly exercised declaration constructors.
The two radix-decoder guard flips remain unreached. [Template](TEMPLATES.toml) · [AST pattern](PATTERNS.toml) · [Batch evidence](evidence.toml)

Run from `semantics/starstream-krs/` after building the native parser observer.

```sh
bun progress.ts run syntax syntax/kink/formal-lists compare --locked
bun progress.ts run syntax syntax/kink/formal-lists run --locked
bun progress.ts run syntax syntax/kink/formal-lists coverage --locked
bun progress.ts run syntax syntax/kink/formal-lists query --verify --locked
krs kink fuzz --corpus syntax/kink/formal-lists --template mixed-formals-with-trailing-public --pattern private-public-private-public-trailing --cases 32 --seed 0 --locked
krs kink run --corpus syntax/kink/formal-lists --only private-trailing-separator-becomes-semicolon --full --program formal-reused-private-trailing-comma
```
