# Mutable enum locals

These authored programs read the active variant of a closed enum after assignment.
The Option case reads `7` after replacing `None` with `Some(7)`.
The user enum case reads `42` after assigning `Full(42)` and reads `0` after clearing that same local in a branch.

The fixture generator checks the mutable `LetValue`, initial tag, subsequent `Assign` tags and payloads, and the match's `ValueLocal` against the same slot and structural type.
It also checks that an unconstrained `Option::None` mutable local and an `Option<i64>` UTXO storage field retain their existing refusal reasons.
These controls bound the change to activation-local data.

The separate native source observer accepts both readback inputs at revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
The KINK native observer creates the Wasmtime component from those same inputs and invokes `read` with each case's recorded arguments. [Native component observer](../graph/exports/ordinary-helper/native.rs)

Run from `semantics/starstream-krs` with `KRS` and `STARSTREAM_NATIVE_COMPONENT_ORACLE` set to the configured KRS and pinned native component executables.

```sh
leaf=interpret/kink/mutable-enums
bun "$leaf/generate.ts"
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 1 --locked
```
