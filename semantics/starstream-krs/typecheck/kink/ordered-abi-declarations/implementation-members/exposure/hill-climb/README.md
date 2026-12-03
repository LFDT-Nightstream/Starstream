# ABI exposure mutations

This leaf runs the checked graph model on four source-derived fixtures.
Its end projection compares the checked artifact, outcome and diagnostic fields.
The checked native comparison remains in the parent leaf.

| Mutation | Witness |
| --- | --- |
| `yield-accepts-unimplemented-declaration` | Yielded same-spelling declaration from the other module has no implementation. |
| `yield-reverses-source-order` | Two distinct yielded declarations with observed order right then left. |
| `implementation-drops-declaration-method-order` | Implementations with different declaration and body orders. |
| `empty-abi-has-no-declaration` | A real imported empty ABI resolved through an alias. |

The first witness checks the KRS membership obligation described in the parent leaf, including the corresponding native phase difference.
The other checks use the same admitted sources as the matching native comparison.

Run from `semantics/starstream-krs` with the configured KRS:

```sh
leaf=typecheck/kink/ordered-abi-declarations/implementation-members/exposure/hill-climb
bun "$leaf/generate.ts"
krs kink emit --corpus "$leaf"
krs kink query --package starstream-typecheck --definition graph --corpus "$leaf" --full
krs kink query --package starstream-typecheck --definition graph --corpus "$leaf" --full --verify --locked
krs kink run --package starstream-typecheck --definition graph --corpus "$leaf"
krs kink run --package starstream-typecheck --definition graph --corpus "$leaf" --jobs 2 --compile-workers 2 --locked --output json
```

The run projection is named `abi-exposure-artifact` in `FLOW.toml`.
The replay used k-rust `0.8.0+src.af61941028fb3cb16cbd4cf84c0d07c2` and KINK build `d01699e27862905fca42687dc992553dbc3c915fa4080a7e61fea5341d0c2f53`.
The normal locked replay confirmed all four kills with the same witnesses and kept the run records unchanged.
Adding `--verify` to that locked mutation command returned exit 3 with `verify-judges-no-projection` for each of the four named projection records.
The result still reported four killed mutations and zero data findings. The verify invocation kept the records unconfirmed.
