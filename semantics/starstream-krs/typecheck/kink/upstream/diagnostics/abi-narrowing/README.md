# ABI narrowing

The required comparison covers all six original native checker selectors and twenty-one controls.
It compares acceptance and diagnostic categories.
The checker resolves narrowed methods using ABI signatures, including parameters and result, and reports E0048 for unknown methods.
The other original rejections require a UTXO receiver and a known ABI.

A direct named receiver uses the allowance of its lexical `if … is` binding.
A second direct method call on that binding reports E0049, including across mutually exclusive branches.
Separate narrowings get separate allowances even when they name the same variable or ABI.
The controls also cover fresh lexical shadowing and a single syntactic call within a loop.

The pinned compiler counts calls whose typed receiver is a direct scoped name.
Grouping retains the original method receiver and bypasses the direct-name count.
The grouped acceptance control calls the same receiver once directly and once through parentheses. [Native tracking](../../../../../../../starstream-compiler/src/typecheck/infer.rs#L3797)

The native checker can bypass the count using a new alias and can charge a same-spelling ABI alias against an outer narrowing.
The checked static model tracks lexical binding identity and preserves declared ABI types through internal aliases. [Nominal ABI comparisons](../abi-values/README.md)
A direct second call to a resolved method reports E0049 before checking argument count or argument expressions. A first call or grouped receiver still reports E0030 for the wrong arity. A second unknown method reports E0048. If the receiver is a scalar and the requested ABI is missing, both checkers report E0046 first. The controls exercise an annotated integer and an inferred Boolean.
Full inference traces and diagnostic locations remain separate snapshot observations.

Run from `semantics/starstream-krs` with `KRS` and the native oracle available.

```sh
bun typecheck/kink/upstream/diagnostics/abi-narrowing/generate.ts --check
"$KRS" kink emit --package starstream-typecheck --definition main --corpus typecheck/kink/upstream/diagnostics/abi-narrowing
bun progress.ts run typecheck typecheck/kink/upstream/diagnostics/abi-narrowing compare --locked --jobs 1
```
