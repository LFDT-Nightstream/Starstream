# Named enum and value import checks

These four cases send the same sources as the parent comparison directly through `starstream-typecheck:graph`. The positive queries check the enum construction and the resolved event owner or effect identity. The effect term carries the ABI and member names. The negative queries check the hidden old event spelling and the local alias diagnostic when a value and a namespace both collide.

The two mutations drop the same-spelling value during a named enum import or check the namespace before the value. The dropped value changes the named event case to `unknown-event`. Reversing the checks changes the double collision from `duplicate-import-binding` to `duplicate-module-namespace`. Native compiler agreement for the source bundles is recorded in the parent corpus.

At the named import checkpoint, all four cases exercised the combined type and value import rule. Tier 1 covered 643 of 4,405 graph obligations on that definition. The four pattern claims passed and both authored mutants were killed. [Tier 1 tooling note](../../../../../docs/kink-coverage-parallelism.md)

```sh
leaf=typecheck/kink/name-resolution/named-enum-values/hill-climb
bun "$leaf/generate.ts"
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink query --corpus "$leaf" --locked
"$KRS" kink run --corpus "$leaf" --full --locked
"$KRS" kink coverage --corpus "$leaf" --tier 1 --locked
```
