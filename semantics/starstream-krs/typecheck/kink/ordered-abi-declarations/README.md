# Ordered nominal ABI declarations

This graph corpus compares six accepted sources and ten refusals with native Starstream at revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
It checks ABI-valued method results and record fields, concrete-to-erased UTXO arguments, and declaration-to-implementation signature checks.
The imported cases retain the provider's ABI identity when a returned ABI has no lexical import at the caller, and when an imported ABI is renamed in a record field and local method signature.

| Control | Recorded result |
| --- | --- |
| Forward, self, and missing ABI result annotation | E0011 |
| Unknown method on the returned ABI | E0048 |
| Scalar passed to an erased UTXO formal or used as a mismatched implementation formal | E0031 |
| Different nominal ABI in a record field | E0008 |
| Forward and missing record field annotation | E0011 |
| Duplicate ABI | E0012 |

The pinned adapter validates the concrete refusal code before comparing the corresponding KRS end and reason.
Two independent queries inspect the checked declaration and method dispatch in the local chain and record cases.
The compound formal-parameter guard, mutable and persistent values, and component serialization remain separate.
The implementation corpus also compares scoped nominal parameters and results, body failures, and ordering against conformance diagnostics. [ABI implementation members](implementation-members/README.md)

Run from `semantics/starstream-krs` with the local `KRS` binary and pinned `STARSTREAM_NATIVE_ORACLE` supporting `--graph-check`.

```sh
leaf=typecheck/kink/ordered-abi-declarations
bun "$leaf/generate.ts"
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 1 --locked
"$KRS" kink query --corpus "$leaf" --full --no-explain --locked
```
