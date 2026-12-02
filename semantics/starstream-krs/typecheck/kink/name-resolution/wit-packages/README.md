# WIT package namespaces

The checker recognizes a declared package independently of the signatures supplied by the host catalog.
These cases preserve the two original algorithm sources and compare their admitted or refused static outcome with the native checker.
The refusal for an absent package compares native E0035 with `unknown-import-package`.
The two catalog controls show that unrelated signatures do not hide a declared package and a matching signature prefix does not declare an absent package.

Package aliases bind child interface namespaces.
The Cardano cases cover a nested runtime call, the required runtime keyword, and an unknown interface namespace in the qualified call path.
A separate positive combines a package alias with named imports from Cardano and Ledger.
The builtin registry witnesses check the named Cardano runtime signature (zero arguments, `i64` result) and the native diagnostic families for an extra argument and a missing `runtime` marker.

Native type checking accepts the nested Cardano call.
Native code generation rejects this call with `no callable found for function 0`.
The corpus compares static behavior.
Named selections and empty dependency imports from a package remain separate source forms.

Run from `semantics/starstream-krs` with the native oracle built and `KRS` set.

```sh
bun typecheck/kink/name-resolution/wit-packages/generate.ts --check
bun progress.ts run typecheck typecheck/kink/name-resolution/wit-packages compare --locked
bun progress.ts run typecheck typecheck/kink/name-resolution/wit-packages query --locked
```
