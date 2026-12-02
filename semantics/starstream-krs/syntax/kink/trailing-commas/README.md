# Trailing commas across declarations and expressions

The fixture preserves the exact source from the pinned compiler selector `typecheck::tests::trailing_commas_everywhere`.
The required AST comparison covers aggregate fields and variants, ABI and function formals, generic arguments, call and constructor arguments, record initialization, match patterns, and the UTXO's yielded ABI list.

The same .star bytes enter the checker corpus. [Trailing yield checker corpus](../../../typecheck/kink/trailing-yield/README.md)

Run from `semantics/starstream-krs` with the native oracle built and `KRS` set.

```sh
bun progress.ts run syntax syntax/kink/trailing-commas compare --locked
```
