# Run changed grammar inputs with the shared executable definition

KINK returns `unknown` with reason `grammar-run-not-supported` when a mutation changes the parsed input but compiles to the same executable definition.
This occurs with a parser ranking change in the Starstream source-to-AST corpus. [Mutation](GRAMMAR-RANKING.toml) · [Cases](FLOW.toml) · [Evidence](evidence.toml)

## Reproduce

Run from `semantics/starstream-krs/` with the corpus's configured KRS build.

```sh
krs kink run --corpus syntax/kink/nested-expressions \
  --mutations syntax/kink/nested-expressions/GRAMMAR-RANKING.toml \
  --full --program block-followed-by-subtraction \
  --program conditional-followed-by-subtraction
```

Both selected cases report `reparse = "different"` and the mutation remains `unknown`.
The parser ranks a complete subtraction ahead of the production for a block-bodied expression followed by another statement.
The mutation changes `avoid` to `prefer` on `blockBlockExpressionThen` and changes which parse is selected.

The change is directly observable before execution.
Use the emitted `definition.k` and a temporary copy with the ranking edit above.
Parse the two selected cases at sort `SourceFile` in module `STARSTREAM-SYNTAX-TERMS-SYNTAX` using k-rust's `ProgramParser`.
The equivalent CLI is `krust kast <definition.k> --module STARSTREAM-SYNTAX-TERMS-SYNTAX --sort SourceFile <input.star> --output json`.
The direct probe used the existing emitted definition and ran both parses without a corpus rebuild.

| Function body | Baseline and native outer form | Mutant form |
| --- | --- | --- |
| `{ 1 } - 2` | `exprSubtract(bracedBlockSyntaxBlock(1), 2)` | `blockBlockExpressionThen(bracedBlockSyntaxBlock(1), exprNegate(2))` |
| `if (flag) { 1 } else { 2 } - 3` | `exprSubtract(conditionalSyntaxConditional(...), 3)` | `blockBlockExpressionThen(conditionalSyntaxConditional(...), exprNegate(3))` |

## Requested behavior

When both inputs parse and the starts differ, use the already compiled executable definition to run both starts under the normal input checks and execution budget.
Compare their ends with the existing projection and record `parses-differently` when the projected observations differ.
For these two cases, the `ast` projection exposes the different bodies and the `acceptance` projection agrees because both sides parse.
Same-start cases can keep the existing fast path.

The grammar runner already uses the shared compiled definition for a mutant that newly accepts a stated parse rejection via `run_mutant_alone`.
The missing case is comparing two accepted inputs with different starts under equivalent compilation.
