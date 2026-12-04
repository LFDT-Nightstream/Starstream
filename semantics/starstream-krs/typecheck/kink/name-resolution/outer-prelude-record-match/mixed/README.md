# Mixed tuple and record payloads under Result

The checker coverage matrix combines the projected tuple on `Result::Ok` with the named record on `Result::Err`.
The absent Ok remainder gives E0027, and a duplicate tested Ok row gives E0028.
The original complete test emits `[17, -2, 41]` for the tuple literal hit, untargeted Ok and record-field read.

The [receipt](NATIVE-RECEIPT.json) binds exact source and observer digests.
The guest runs through the checked graph and pinned native Wasmtime.
Use the [parent environment](../README.md) and run:

```sh
leaf=typecheck/kink/name-resolution/outer-prelude-record-match/mixed
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
```
