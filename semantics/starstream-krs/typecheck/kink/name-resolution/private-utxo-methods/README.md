# Private UTXO method checking

The two original compiler cases check that a private UTXO helper can resume and that external dot access reports E0048.
For a concrete UTXO, KRS reports the latter as `abi-method-not-found`.
The controls check a later lexical caller, recursion, a forward reference reporting E0001, and rejection of dot access inside the defining UTXO.
They also check private helper shadowing and source-order shadowing between a helper and a storage field.

The checked private declaration uses a UTXO identity and its ordinal among checked members.
Its lexical target distinguishes an earlier helper from a later helper of the same name.
These cases exercise lexical visibility for private helpers. Bare calls to earlier public or ABI members and access through erased resource handles have separate checking obligations.
The same-instance storage witness exercises the downstream guest linkage. [Interpreter corpus](../../../../interpret/kink/graph/private-utxo-methods/README.md)

Run from `semantics/starstream-krs` with the native oracle built and `KRS` set.

```sh
bun typecheck/kink/name-resolution/private-utxo-methods/generate.ts --check
bun progress.ts run typecheck typecheck/kink/name-resolution/private-utxo-methods compare --locked
```
