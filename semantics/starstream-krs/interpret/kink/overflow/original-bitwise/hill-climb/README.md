# Bitwise guest hill-climb

This corpus selects 24 witnesses from the [original Core comparison](../README.md).
It uses the same case files and checked graphs as the frozen native run.
The patterns observe checked returns, both boolean comparison outcomes, signed and unsigned right shift, subword wrapping and traps.
The mutation projection keeps the terminal outcome, reason and return or trap.

Generate the parent corpus before running the leaf.
The checker graph generation is shared with the 50-call comparison.

```sh
bun interpret/kink/overflow/original-bitwise/generate.ts
leaf=interpret/kink/overflow/original-bitwise/hill-climb
"$KRS" kink query --corpus "$leaf" --locked
"$KRS" kink coverage --corpus "$leaf" --tier 1 --output json
"$KRS" kink run --corpus "$leaf" --locked --compile-workers 2 --jobs 2
```
