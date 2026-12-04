# Original explicit host component imports

This corpus compares the complete explicit `starstream:std/*` host import sets in the 38 accepted original `snapshots::inputs` components at Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`. [Native snapshot wrapper](../../../../../../starstream-to-wasm/tests/snapshots.rs)

| Original source | Selected interface | Complete members |
| --- | --- | --- |
| `blockheight.star` | `starstream:std/cardano` | `block-height() -> i64` |
| `import_public_key.star` | `starstream:std/ledger` | `public-key`, a record with `dummy: u64` |
| Remaining accepted originals | None in each of 36 components | None |

Both peers verify the source bytes at the pinned revision.
The checked observer uses the selected source module's `Definition::HostImports` and the existing Cardano and ledger WIT catalogs.
It reads the bindings requested by the source. For example, the Cardano catalog also has `current-slot`, which the program does not import.
The native observer uses the sealed named-type decoder's actual component world. It verifies that the imported interface belongs to its named package, checks the result carrier of the freestanding `block-height`, and follows the world `public-key` alias to the record owned by the ledger interface. [Pinned component decoder](../../component-exports/original-named-types-completion-target/README.md)

The comparison retains the interface and member identities, ordered function carriers, and record field labels and carriers.
`require_hash_preimage.star` supplies a control with a pinned linked library and an empty explicit host set.
Builtin and UTXO context transport interfaces have separate scope, as do cross-contract calls, dynamic UTXO imports and effect imports.
The two original checker rejections retain separate evidence at the checker boundary. [Original checker signatures](../../../../typecheck/diagnostics-kink/wasm-upstream/checked-signatures/README.md)

Use the existing completion-target named-type decoder and the SHA-256 library from the frozen native census. The comparison needs no additional native observer.

```sh
leaf=typed-ast/kink/host-interface/original-inputs-completion-target
export STARSTREAM_AGGREGATE_TYPES_NATIVE=/absolute/path/to/pinned/named-type-decoder
export STARSTREAM_COMPLETION_SHA256LIB=/absolute/path/to/frozen/sha256lib.wasm
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 3 --locked
```
