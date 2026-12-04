# Bitwise checker hill-climb

This corpus uses the original source fixtures on the direct checker facet.
That facet exposes the shared operand constraints and checked artifact that the graph checker uses.
The five original negative inputs exercise boolean operands and mismatched shift widths.
Positive patterns observe the typed operator tree, signed and unsigned shift widths, and the retained discarded shift.
The mutation projection observes admission, the checker reason and the checked program.

The [original checker comparisons](../README.md) use the frozen native diagnostic observer.
This leaf checks the KRS rules and artifacts behind that comparison.

```sh
leaf=typecheck/kink/bitwise-upstream/hill-climb
"$KRS" kink query --corpus "$leaf" --locked
"$KRS" kink coverage --corpus "$leaf" --tier 1 --output json
"$KRS" kink run --corpus "$leaf" --locked --compile-workers 2 --jobs 2
```
