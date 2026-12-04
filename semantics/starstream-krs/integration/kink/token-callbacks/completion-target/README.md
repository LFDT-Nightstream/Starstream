# Completion-target token mint, load and burn

This leaf independently checks the three original `starstream-runtime/token_mint_burn` selectors at Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.
Each peer verifies the exact `token_mint_burn.star` source before observing the selected action sequence.

| Original selector | Compared observations |
| --- | --- |
| `my_mint` | Host mint, logical storage total 1, burn of that handle returning `U64(1)`, one qualified event and zero UTXO outputs. |
| `load` | Load total 42, logical storage readback, a burn returning `U64(42)`, one qualified event and an empty UTXO output list. |
| `call_token_mint` | Normal completion of the original zero-argument coordinator, ordered qualified event values 10, 1, 20, 1, and an empty UTXO output list. |

The native peer reuses the original host-mint, script and load observers. The script observer validates that the native output list is empty before returning the events. The load observer returns a separate output-cleanup reading.
The KRS peer checks the source-derived guest, including the loaded token's consumed state and empty continuation, invocation and effect state. Its output observations come from the actual guest trace.
Native component inventory, the raw `S64` storage carrier and the physical Wasmtime table and stack assertions remain native observations.
The historical leaves and their locks retain their existing reference.

From `semantics/starstream-krs`, use a prepared archive at the completion pin and the warmed test-profile target. The builder verifies archive source and lock provenance and writes a binary and source attestation.

```sh
leaf=integration/kink/token-callbacks/completion-target
export STARSTREAM_COMPLETION_TOKEN_MINT_LOAD_ORACLES=/absolute/path/to/observer-directory
bun "$leaf/build-native.ts" /absolute/path/to/pinned/archive "$STARSTREAM_COMPLETION_TOKEN_MINT_LOAD_ORACLES"
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
```
