# Checking statement sequencing and mutable tuple bindings

`resume;` checks that the containing method can resume. The checker checks any following source in the same lexical scope.
The checked body ends at the resumption. The remaining source does not enter the interpreter's checked block.
The cases compare a valid remainder, a wrong initializer or tail type, a non-unit method, and use outside a UTXO.

A terminal mutable tuple binding checks the initializer and the structural pattern before producing a unit result.
The cases compare nested bindings, a scalar scrutinee, refutable Boolean and integer patterns, and repeated names.
The native observer uses the pinned compiler to compare admission and the diagnostic family for the same source.
[Source AST corpus](../../../syntax/kink/body-sequencing/README.md)

Run from `semantics/starstream-krs` with the pinned KRS executable configured.

```sh
leaf=typecheck/kink/body-sequencing
bun typecheck/kink/upstream/checked-facts/build-native.ts "$leaf/../name-resolution/native-check.rs" "$leaf/.native-check-oracle"
bun "$leaf/fixtures.ts"
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --locked
"$KRS" kink query --corpus "$leaf" --locked
"$KRS" kink run --corpus "$leaf" --locked
```
