# ABI and effect syntax

The corpus compares parser acceptance on 37 sources and ASTs on all 17 admitted sources.
It reuses the two upstream effect fixtures and adds cases for the four effect signature forms, mixed parameter disclosure and annotations, qualified emit calls, and heterogeneous arguments.
The handler cases include scoped names, scalar and structural patterns, empty and nested scopes, trailing separators, and malformed parameter lists. [Corpus](FLOW.toml) · [Native ABI grammar](../../../../../starstream-compiler/src/parser/definition/abi.rs) · [Native handler grammar](../../../../../starstream-compiler/src/parser/statement.rs#L94)

The observer projects the native AST into the KRS source vocabulary.
It uses the native callee and tuple spans to recover trailing commas in handler, named tuple, anonymous tuple, and record pattern lists.
It distinguishes a shorthand record field from an explicit same-name binding by the spans of the two identifiers. [Native AST projection](../native-ast.rs#L922)

The native parser sources and the two reused fixtures match the pinned Starstream revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.

## Mutation and coverage batch

Four existing sources killed all five selected grammar edits in the first mutation run.
The edits change the punctuation of effect signatures, how qualified emit arguments are delimited, the parameterized handler keyword, and the trailing handler pattern separator.
All twenty malformed sources continue to match native rejection.
The full mutation lock includes the original effect parameter fixture as the representative for the return arrow and handler keyword edits. [Batch evidence](evidence.toml) · [Mutations](MUTATIONS.toml)

The coverage campaign generated one typed script with a qualified emit in tail position.
Its locked AST pattern checks the qualified callee, integer and Boolean arguments, tuple, nested call, and trailing comma.
The native parser agrees on the full AST.
Tier-1 coverage rose from eleven to twelve obligations when the typed script declaration constructor became covered.
The emitted parser definition has the same hash in this corpus, numeric lexing, and formal lists.
The selected mutation report records four live and ten reused baseline observations. [Template](TEMPLATES.toml) · [AST pattern](PATTERNS.toml) · [Corpus record](kink.lock)

The nested qualified-emit production remains open in KINK's execution-derived coverage.
An eight-case search on the qualified-emit template exhausted its budget without a counted hit.
The native AST comparison and the KINK pattern both witness that nested expression in the exported tree.
The two radix-decoder guard flips remain unreached by these parser cases.

Run the locked comparison from `semantics/starstream-krs/` after building the native parser observer.

```sh
bun progress.ts run syntax syntax/kink/abis-effects compare --locked
bun progress.ts run syntax syntax/kink/abis-effects run --locked
bun progress.ts run syntax syntax/kink/abis-effects coverage --locked
bun progress.ts run syntax syntax/kink/abis-effects query --verify --locked
krs kink fuzz --corpus syntax/kink/abis-effects --template qualified-emit-tail --cover syntax:crate::Declaration::ScriptWithoutParameters --cases 32 --seed 0 --locked
krs kink run --corpus syntax/kink/abis-effects --full --program effect-signature-forms --program emit-qualified-heterogeneous --program handler-structural-patterns --program handler-trailing-binding-separator
```
