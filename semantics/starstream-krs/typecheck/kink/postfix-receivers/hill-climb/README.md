# Open method receiver classification

The standalone checker uses two exact sources from the parent postfix receiver corpus.
The trap receiver requires the field-access diagnostic before the checker reaches its unbound argument.
The other source requires the intrinsic unbound-name diagnostic from inside the receiver block.
Both reject with an empty checked program. [Frozen native peers and source identities](../PROVENANCE.toml)

The mutation restores the unsupported result for a checked receiver whose type remains open.
It targets the shared method receiver equation.
Use the trap receiver as the first mutation witness.

```sh
leaf=typecheck/kink/postfix-receivers/hill-climb
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink query --corpus "$leaf"
"$KRS" kink run --corpus "$leaf" --full --program trap-receiver --compile-workers 1 --jobs 1
"$KRS" kink run --corpus "$leaf" --compile-workers 1 --jobs 1
"$KRS" kink query --corpus "$leaf" --locked
"$KRS" kink run --corpus "$leaf" --compile-workers 1 --jobs 1 --locked
```
