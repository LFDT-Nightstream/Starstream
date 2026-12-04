# Original Wasm fixture checker signatures

This leaf uses the original bytes from the sibling native checker snapshot inventory. Its two observers run the pinned native compiler and the canonical KRS syntax and checked module graph boundaries on the same inputs. The typed fixture package supplies the bytes and entry path. The required KINK check is `original-wasm-fixture-checked-boundaries` under `checked-declarations-and-signatures`.

The accepted view compares the selected module's declared contract marker, named structural aggregate shapes, ABI names and UTXO and token names. It compares ordered labeled parameter types and result types for defined scripts and helpers, UTXO constructors and methods, token lifecycle methods and callbacks, and ABI methods, effects and events. Record fields, tuple members and enum cases and payloads retain their own order. The outer declaration and signature lists are ordered by identity for comparison. Local nominal types identify the named declaration in the selected module. The pinned native built-in Token ABI is normalized by identity to the root token type. ABI effect roles use the normalized checked effect identity for the ordinary ASCII names in this corpus. Embedded test bodies, storage schemas, import signatures, inferred traces, source locations, and Wasm emission remain separate observations.

The rejected view compares the leading type diagnostic family:

| Original fixture | Pinned native diagnostic sequence | KRS leading family |
| --- | --- | --- |
| `utxo_storage_err.star` | E0001 | E0001 (`unbound-name`) |
| `utxo_impl_abi_err.star` | E0048, E0048, E0030, E0009 | E0048 (`abi-method-not-found`) |

The 38 accepted and two rejected cases use all 40 exact originals at `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`. This includes the empty declaration in `utxo_nothing.star` and its use as a concrete resource type in `utxo_types.star`. The original acceptance and AST observations remain in the syntax corpus.
The check also compares the presence of type warnings on either outcome. The pinned native and KRS warning lists are empty in all 40 cases.

`blockheight.star` uses the existing Cardano WIT catalog. `import_public_key.star` uses the ledger WIT catalog read from the repository's WIT file. The preimage fixture keeps the original `inputs/require_hash_preimage.star` workspace entry and reads the same prebuilt `sha256lib.wasm` dependency in both paths. The replay recorded here used the library with SHA-256 `cd63cad4c4b9ac883656b7a6c24c152c82224c475cb7201ffcef696a71934889`. Use `STARSTREAM_UPSTREAM_SHA256LIB` to set its path when it is outside the default repository target directory.

From `semantics/starstream-krs`, regenerate and replay the scoped comparison with the repository-configured KRS executable:

```sh
leaf=typecheck/diagnostics-kink/wasm-upstream/checked-signatures
bun typecheck/kink/upstream/checked-facts/build-native.ts "$leaf/native.rs" "$leaf/.native-oracle"
bun "$leaf/generate.ts" --check
krs kink compare --package starstream-diagnostic-input --definition main --corpus "$leaf"
krs kink compare --package starstream-diagnostic-input --definition main --corpus "$leaf" --locked
```

`STARSTREAM_CHECKED_SIGNATURES_ORACLE` can reference a previously built native observer. The two optional model paths `STARSTREAM_SOURCE_MODEL` and `STARSTREAM_CHECKER_MODEL` select frozen syntax and checker workspaces for reproducing a checkpoint.
