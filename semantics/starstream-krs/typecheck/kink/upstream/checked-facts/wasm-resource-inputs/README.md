# Checked UTXO and token bodies in the original Wasm fixtures

The native and KRS peers typecheck the exact source bytes at Starstream revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a` through their ordinary checked module graphs.
The comparison selects the following declarations and their checked bodies.

| Original fixture | Compared facts |
| --- | --- |
| `utxo_public.star` | `Counter` storage, both constructors with ordered writes and empty or `Extra` yields, both public methods with resume and disclose, and the local `Extra` implementation and dispatch order |
| `utxo_types.star` | Empty `MyUtxo` declaration and the checked unit body and parameters of `script_accepts_utxos`, distinguishing erased `Utxo` from nominal `MyUtxo` |
| `token_mint.star` | Indexed `u32` storage, the checked mint initialization, and the empty callbacks of the built-in `Token` ABI |
| `token_mint_burn.star` | Unindexed `u64` storage, mint, burn and attachment callbacks, the resolved burn event and storage result, plus the script's resolved mint and burn calls and ordered events |
| `token_attach.star` | Mint initialization, checked increment and decrement in the built-in callbacks, their resolved events, the `Holder` constructor, and script call sites with nominal and erased token types and the explicit checked upcast |

The projection retains typed storage reads, concrete integer values and resolved local declaration identities for the named bodies.
The original inference logs, embedded test bodies, guest execution, and emitted Wasm are separate assertions. [Original selector](../../../../../../../starstream-to-wasm/tests/snapshots.rs#L121) · [KINK lock](kink.lock)

Run from `semantics/starstream-krs` with the pinned KRS executable configured.

```sh
leaf=typecheck/kink/upstream/checked-facts/wasm-resource-inputs
bun typecheck/kink/upstream/checked-facts/build-native.ts typecheck/kink/upstream/checked-facts/native.rs "$leaf/.native-oracle"
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
```
