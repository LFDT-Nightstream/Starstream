# Nested match and block expressions

The source AST comparison agrees with the pinned native parser on 30 admitted programs. The acceptance comparison agrees on 41 decisions, including the 30 admitted programs and 11 malformed ones. Five raw native AST snapshots preserve representative nested and empty forms. [Source comparisons](FLOW.toml) · [Native AST snapshots](native/FLOW.toml) · [Native expression grammar](../../../../../starstream-compiler/src/parser/expression/primary/mod.rs)

`BlockBodiedExpr` places braced blocks, matches, and conditionals in the expression grammar. Branches and match arms use the same explicit empty or nonempty braced body. `BlockExpressionThen` represents a block-bodied expression followed by a statement without a semicolon. The parser prefers the whole expression when braces precede a binary operator, as in `{ 1 } - 2`. [KRS source constructors](../../src/lib.rs) · [Native statement grammar](../../../../../starstream-compiler/src/parser/statement.rs#L115)

The optional comparison records the same acceptance difference in four scrutinee forms. Native reads `{}` as a struct initializer after `value`, `scope::value`, `1 + value`, and `-value`, and then requires match-arm braces. KRS accepts the four as empty matches. Both parsers accept `value {}` when another pair of braces follows, and agree on empty matches after `(value)`, `value.field`, and `1 + (value)`. Native checking reports a grouped `i64` empty match as non-exhaustive. [Native match grammar](../../../../../starstream-compiler/src/parser/expression/primary/match_expr.rs) · [Native struct constructor grammar](../../../../../starstream-compiler/src/parser/expression/primary/struct_constructor.rs)

The language grammar permits both zero fields in a struct initializer and zero arms in a match without specifying this brace priority.
The native primary parser explicitly prefers a struct initializer over a scoped name, and its match parser consumes the scrutinee expression before looking for an arm list.
Adding a second pair of braces to each disputed source produces a native AST with an empty struct initializer in the scrutinee, including under addition and negation.
The grouped integer controls reach the separate exhaustiveness check.
This leaves a source grammar decision about precedence before empty arm lists. [Language grammar](../../../../../docs/language-spec.md#grammar) · [Primary expression choice](../../../../../starstream-compiler/src/parser/expression/primary/mod.rs) · [Native exhaustiveness call](../../../../../starstream-compiler/src/typecheck/infer.rs#L3648)

The checker covers the existing tail blocks, tail matches, empty branch and arm bodies, and conditional statements followed by another statement. The original public UTXO nested-yield test also passed through the updated source, checked, and guest artifacts in isolation. Nonempty scoped blocks and matches in value positions, empty matches, and intervening block or match statements still have an explicit unsupported checker verdict. Checking those value contexts needs a scoped result and the enclosing function result for an explicit `return`. [Body and value planning](../../../typecheck/src/plan.rs) · [Arm and conditional planning](../../../typecheck/src/control.rs) · [Checked control vocabulary](../../../typed-ast/src/lib.rs)

## Mutation and coverage evidence

The locked mutation campaign kills eight changes using existing block, match, empty, and subtraction cases. Removing the sequencing rank makes both subtraction cases ambiguous. Reversing that rank also changes both parses, and KINK reports `grammar-run-not-supported` because the mutant compiles to the same executable definition. Four AST patterns check the selected grouping, sequencing, and empty bodies directly. [Mutations](MUTATIONS.toml) · [Ranking probe](GRAMMAR-RANKING.toml) · [AST patterns](PATTERNS.toml)

The direct grammar probe preserves both accepted subtraction witnesses and exposes their changed terms under the ranking mutation. The baseline and native forms use subtraction, and the mutant sequences the block or conditional before a negated literal. [Direct reproduction and KINK request](KINK-GRAMMAR-RANKING.md)

Execution-derived tier-1 coverage records 13 of 305 syntax, rule, and requirement obligations. Its open nested production rows include braces, match arms, and semicolonless sequencing. The parser assembles their enclosing declarations, and native AST comparisons and patterns observe the nested terms directly. [Parser rules](../../src/parse.rs) · [Batch evidence](evidence.toml)

The native parser files and reused upstream source match revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`. Run the locked checks from `semantics/starstream-krs/`.

```sh
bun progress.ts run syntax syntax/kink/nested-expressions compare --locked
bun progress.ts run syntax syntax/kink/nested-expressions/native compare --locked
bun progress.ts run syntax syntax/kink/nested-expressions run --locked
bun progress.ts run syntax syntax/kink/nested-expressions coverage --locked
bun progress.ts run syntax syntax/kink/nested-expressions query --verify --locked
```
