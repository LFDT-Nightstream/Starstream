# Checked import and ABI bodies in the original Wasm fixtures

Both peers typecheck the exact original inputs at Starstream revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a` through their ordinary checked module graphs.
The comparison follows typed declaration and call identities and selects the following facts.

| Original fixture | Compared facts |
| --- | --- |
| `blockheight.star` | Resolved Cardano runtime import typed `() -> i64`, both calls in `reexport`, and the call to that script from `second` |
| `if_abi.star` | The `hello` method-set probe on the original UTXO argument, the narrowed `MyAbi` receiver and method call, and the `i32` fallback |
| `import_public_key.star` | Resolved ledger type import with its checked record shape, the typed parameter of `foo`, and its unit body |
| `require_hash_preimage.star` | Resolved Wasm artifact and export and their checked signature, constructor storage and yield, ABI implementation with hash call, trap condition and resume, and the two scripts' resolved constructor and method calls |
| `score.star` | Storage, constructor yield and event, method bodies and ABI method order, and the script's resolved constructor and `Score` method calls |

The checked native WIT imports carry the interface and Starstream name, so the peers compare the common Starstream spelling for those names.
The ABI probe itself carries the method set in KRS, and the taken branch retains the named ABI on the narrowed receiver.
The native Wasm module records the original export name, which the comparison keeps alongside its checked workspace path.
The original inference logs, embedded tests, native WIT output and guest execution are separate assertions. [Original selector](../../../../../../../starstream-to-wasm/tests/snapshots.rs#L121) · [KINK lock](kink.lock)

The preimage source uses the pinned symlink's target bytes at `examples/require_hash_preimage.star` and the original `inputs/` entry layout.
Both peers use the existing `sha256lib.wasm` artifact at SHA-256 `cd63cad4c4b9ac883656b7a6c24c152c82224c475cb7201ffcef696a71934889`, also recorded in the [checked-signature receipt](../../../../diagnostics-kink/wasm-upstream/checked-signatures/README.md).
Set `STARSTREAM_UPSTREAM_SHA256LIB` if that prebuilt artifact is outside `target/wasm32-unknown-unknown/release/` at the repository root.

Run from `semantics/starstream-krs` with the pinned KRS executable configured.

```sh
leaf=typecheck/kink/upstream/checked-facts/wasm-linked-inputs
bun typecheck/kink/upstream/checked-facts/build-native.ts typecheck/kink/upstream/checked-facts/native.rs "$leaf/.native-oracle"
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
```
