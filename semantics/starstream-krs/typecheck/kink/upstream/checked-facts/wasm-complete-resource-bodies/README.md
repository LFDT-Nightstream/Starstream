# Whole checked bodies of the original resource fixtures

Both peers typecheck the original source bytes from Starstream revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
Each peer enumerates the whole checked source module and compares every named routine, resource member, and embedded test body.
The observers independently require the following counts.

| Original fixture | Named routines and resource members | Embedded tests |
| --- | ---: | ---: |
| `utxo_public.star` | 5 | 5 |
| `token_attach.star` | 6 | 1 |
| `require_hash_preimage.star` | 4 | 3 |
| `score.star` | 6 | 1 |
| Total | 21 | 10 |

The projection retains tests by source ordinal and description, the order of body operations, exact scalar operands, lexical bindings, nominal resource and resolved method ownership, event targets, and checked import bindings.
Native lexical names and KRS slots refer to the same scoped bindings.
Concrete checked method calls retain the nominal receiver declaration and method name.
For an implemented ABI method, the checked target also carries the ABI declaration.
The comparison validates the receiver owner and preserves the native method selector in the normalized body.
The comparison uses the shared checked-body normalization for unit tails, lexical references, and lowered Boolean inequality.
Native source spans and written visibility metadata, original inference logs, guest results, and emitted Wasm are separate assertions. [Original selector](../../../../../../../starstream-to-wasm/tests/snapshots.rs#L121) · [KINK lock](kink.lock)

The preimage fixture uses the pinned symlink target `examples/require_hash_preimage.star` with its original `inputs/` entry layout.
Both peers require the original `sha256lib.wasm` dependency with SHA-256 `cd63cad4c4b9ac883656b7a6c24c152c82224c475cb7201ffcef696a71934889`.
Set `STARSTREAM_UPSTREAM_SHA256LIB` to the path of that prebuilt artifact when it is outside the repository root's `target/wasm32-unknown-unknown/release/`.

Run from `semantics/starstream-krs` with the pinned KRS executable configured.

```sh
leaf=typecheck/kink/upstream/checked-facts/wasm-complete-resource-bodies
bun typecheck/kink/upstream/checked-facts/build-native.ts typecheck/kink/upstream/checked-facts/native.rs "$leaf/.native-oracle"
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
```
