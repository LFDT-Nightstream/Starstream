# By-value entry signatures

These are both exact source literals from `starstream-proving-runtime/tests/coordinator_calls.rs::scripts_with_by_value_signatures_can_be_an_entry` at `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
`fixture.ts` verifies the original bytes and SHA-256 without adding a trailing newline.
Both comparison peers read the exact bytes delivered by KINK.
The native observer hashes the raw input it compiled, and the adapters keep that digest in the declaration view and template snapshots.

| Source | Shared checked export declaration | Native-only ABI observation |
| --- | --- | --- |
| `by-value-utxo.star` | `helper(value: AnyUtxo) -> Unit` | Borrow of the `starstream:std/builtin` resource `utxo`, one direct `I32` |
| `by-value-pair.star` | `helper(value: { a: I64, b: I64 }) -> Unit` | Record with the same ordered fields, two direct `I64` parameters |

The required `by-value-export-declarations-match` check compares the declaration extracted from the KRS checked graph against the declaration decoded from pinned native core Wasm WIT metadata.
The resource projection validates the exact native resource and compares its erased UTXO type with the checked graph.
The native borrowing mode is recorded in the template snapshot.
The record comparison checks field names, order, and types.

The separate `native-by-value-entry-template` snapshot calls the original native compilation helper, then `build_component_templates(&core, &["helper"], &[0; 32])` and checks that the resulting export function reference is present.
The native declaration mode stops before template preparation.
The snapshot retains native source SHA, WIT signature, canonical ABI signature, and successful template preparation.
No proof, transaction call, or KRS Wasm emission runs.
The shared declaration comparison covers neither templates in KRS nor opaque argument commitments, interleaving proofs, or wire identities.

## Replay

Run from `semantics/starstream-krs`.

```sh
export STARSTREAM_KRS_DIR="$PWD"
export KRS=/path/to/k-rust/target/debug/krs
export CARGO_NET_OFFLINE=true CARGO_BUILD_JOBS=2
peer="${STARSTREAM_BY_VALUE_CORPUS:-$PWD/typecheck/kink/by-value-entries}"

bun "$peer/fixture.ts"
bun "$peer/build-native.ts"
"$KRS" kink emit --corpus "$peer"
"$KRS" kink compare --corpus "$peer" --lock "$peer/kink.lock" --jobs 2 --locked
```

[The native observer](native.rs) imports the pinned original compile helper and the existing native template API.
The builder archives the pinned source into a temporary directory, reuses the dependency lock of the existing native ledger observer, and builds a standalone executable into the leaf as `.native-oracle`.
`STARSTREAM_PINNED_REPO` can reuse a local archive and `CARGO_TARGET_DIR` can reuse the native Cargo target.
`STARSTREAM_BY_VALUE_ORACLE` can select an existing build of the same observer during comparison.
The temporary Cargo package and generated executable are not source files of the leaf.

To regenerate the pinned native snapshots, run `krs kink accept --corpus "$peer" --projection native-by-value-entry-template`.

The locked replay held for both shared declarations and matched both native template snapshots.
