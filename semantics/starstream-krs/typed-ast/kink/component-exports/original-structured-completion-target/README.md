# Original structured coordinator exports

This leaf compares the freestanding coordinator signatures with structured or resource carriers in the original single-file snapshots at Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.
Both peers verify the original source bytes at that revision.

| Source | Freestanding exports and structured or resource carriers |
| --- | --- |
| `if_abi.star` | `maybe-hello` borrows the builtin UTXO |
| `import_public_key.star` | `foo` takes a record containing `dummy: u64` |
| `let_else.star` | `unwrap-or-zero` takes `option<i64>` |
| `option_result.star` | `run` takes a record containing `x: option<i64>`, then `result<i64, bool>` |
| `require_hash_preimage.star` | `create-hash` returns an owned local `RequireHashPreimage` and `consume-hash` borrows that same nominal resource |
| `struct_param.star` | `total-value` takes a record containing `amount: i64` and `price: i64` in order |
| `token_attach.star` | `attach-any` borrows a builtin token and UTXO, and `move-token` borrows two builtin UTXOs |
| `utxo_types.star` | `script-accepts-utxos` borrows the distinct builtin `Utxo` and local `MyUtxo` resources |

KRS obtains names and declaration identities from its actual checked component-interface plan.
It joins each planned export to its checked script and observes the ordered parameter and result shapes.
Checked resource declarations identify the local provider and support a nominal interface projection.
The projection records ownership for top-level handles at the coordinator boundary.
For the selected label spellings, underscores become hyphens and camel-case word starts become lowercase hyphen-separated words.

The native peer reads the actual Wasmtime component type.
It filters the exports by component function and embedded-test external ID.
Each actual handle type is matched by Wasmtime resource identity to a declared token or UTXO resource in the component imports.
The comparison covers resource aliases to the builtin and the named local resource interfaces.
For records, the projection compares ordered shape. The independent checked import evidence for `PublicKey` carries its source WIT provider separately from this structural record comparison.

The linked hash case stages the exact native census SHA-256 library at its original relative path.
The source is verified against the original pinned symlink and target.
The imported PublicKey case verifies the pinned ledger WIT bytes before building its KRS type catalog.
The older runtime script-value classifier comparisons retain their own locks.
The scope is logical signatures exposed by the selected components.

From `semantics/starstream-krs`, build the observer from the prepared completion-target archive and cached native dependencies.

```sh
leaf=typed-ast/kink/component-exports/original-structured-completion-target
export STARSTREAM_STRUCTURED_EXPORT_NATIVE=/absolute/path/to/oracle-output
export STARSTREAM_COMPLETION_SHA256LIB=/absolute/path/to/frozen/sha256lib.wasm
bun "$leaf/build-native.ts" /absolute/path/to/pinned/archive "$STARSTREAM_STRUCTURED_EXPORT_NATIVE"
"$KRS" kink emit --package starstream-diagnostic-input --definition main --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
```
