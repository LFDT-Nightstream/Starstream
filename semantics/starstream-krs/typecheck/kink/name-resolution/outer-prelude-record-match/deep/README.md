# Record-valued Option below a projected record field

The declared `Inner.opt: Option<Leaf>` field carries the source record name through the prelude payload.
The complete match covers both Option tags under the outer variant.
Writing a same-layout foreign record under Some gives E0027.
The exact guest emits `[41, 57, -1]` for the first outer tag, the nested Some record, and None.

The [receipt](NATIVE-RECEIPT.json) binds exact source and observer digests.
The guest runs through the checked graph and pinned native Wasmtime.
Use the [parent environment](../README.md) and run:

```sh
leaf=typecheck/kink/name-resolution/outer-prelude-record-match/deep
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
```
