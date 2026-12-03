# Numeric lexing corpus

The corpus compares integer tokens and adjacent arithmetic operators against the pinned native parser.
The hill-climb batch adds a compact subtraction with a negated operand, a two-declaration source after a shebang, and one malformed hexadecimal token.
The native peer agrees on all 33 acceptance decisions and all seven admitted ASTs. [Cases and projections](FLOW.toml) · [Batch evidence](evidence.toml)

The pattern search changed both decimal magnitudes in the template from `7--2` to `3--1` and confirmed the subtraction and negation nodes in the exported AST.
The coverage search confirmed a shrunk source that reaches the declaration-list constructor and also exercises uppercase hexadecimal `B`.
The parse negative `0xg` came from the surviving lowercase-regex mutation.
Tier-1 covered obligations increased from six to ten.
The mutation result moved from one killed and two surviving to three killed.
The two radix-decoding guard flips remain unreached by the source-to-AST facet. [Templates](TEMPLATES.toml) · [AST pattern](PATTERNS.toml) · [Mutations](MUTATIONS.toml) · [Corpus record](kink.lock)

Run from `semantics/starstream-krs/` with the configured KRS executable and native parser observer.

```sh
bun progress.ts run syntax syntax/kink/lexing compare --locked
bun progress.ts run syntax syntax/kink/lexing coverage --locked
bun progress.ts run syntax syntax/kink/lexing run --locked
bun progress.ts run syntax syntax/kink/lexing query --verify --locked
krs kink fuzz --corpus syntax/kink/lexing --template compact-subtract-negated-magnitude --pattern compact-subtract-negated-interior --seed 0 --cases 32 --locked
krs kink fuzz --corpus syntax/kink/lexing --template numeric-declarations-after-shebang --cover syntax:crate::SourceDeclarations::More --seed 0 --cases 32 --locked
```

The before measurement used the same parser and the thirty cases present before this batch.
The batch evidence names the three additions in `baseline.omit_cases`.
The `coverage --tier 1` report gives a like-for-like before and after comparison.
The default coverage command includes both tiers and records the locked obligations.
The KRS front end currently refuses generated grammar sets with `grammar-set-not-judged`.
KINK accepts the written grammar edits here and reparses cases under each edit in mutation `run`.
A grammar-specific `fuzz --kill` request is refused as `grammar-not-run`.
Those mutation rows yield targeted positive and negative inputs through `run`'s grammar-survivor report.
