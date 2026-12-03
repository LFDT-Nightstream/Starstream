# Nominal ABI values

This leaf compares native admission and diagnostic categories for 14 source programs.
It includes inferred and annotated ABI aliases, a mutable alias, alias chains, ABI-typed helper parameters and results, and dispatch on a returned ABI value.
The probes keep ABIs nominal when their method signatures are equal and require a UTXO receiver for a new `is` test.
The original `typecheck::tests::if_is_linear_violation_error` source and the grouped and unknown-member controls preserve the existing direct use checks.

The conditional receiver resolves its method after inference has fixed the receiver's nominal type. Its explicit annotation counterpart is an accepted control under `reports/`.
The optional view records two native false positives caused by the same spelling-based tracker. Both have pinned diagnostic snapshots and independent checked receiver witnesses. [Shadowing reproduction](shadowing/README.md)

The named ABI import is checked independently on the module-graph facet. [Import comparison](imports/README.md)
The guest executes the internal UTXO view path. [Guest comparison](../../../../../interpret/kink/graph/abi-values/README.md)
External guest arguments of an ABI type and token coercion remain open.

Set `KRS` and `STARSTREAM_NATIVE_ORACLE` to the configured executables. Run from `semantics/starstream-krs`.

```sh
corpus=typecheck/kink/upstream/diagnostics/abi-values
"$KRS" kink emit --package starstream-typecheck --definition main --corpus "$corpus"
"$KRS" kink compare --package starstream-typecheck --definition main --corpus "$corpus" --jobs 1 --locked
```
