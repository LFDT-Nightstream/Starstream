# Loaded token entry and storage boundary

This case uses the exact original `send_single_token_from_storage` inputs at Starstream revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
It loads the detached `MyToken` from `token_attach.star` with `attached = 0` and passes it with recipient 17 to `pay_to_public_key.star`.
The upstream assertions check the coordinator entry's flattened arguments, the restored token's setter and the same token's final getter. [Original selector](../../../../../../starstream-proving-runtime/tests/runtime_e2e.rs#L144)

The native observer decodes the captured coordinator and token histories.
It checks that the second entry argument is the same local token handle used by the token setter and the coordinator's attach step.
It compares the raw four-word storage operands from the setter and final getter on that same token process.
The native getter returns a Wasmtime `Val::S64` carrier for core `i64` storage, and its operands correspond to 0 and 1. [Storage export mapping](../../../../../../starstream-to-wasm/src/lib.rs#L499)

The KRS observer checks the checked argument and storage types against the live entry, token declaration and token handle.
The detached token's projected setter and coordinator attachment use the same local alias.
The terminal value comes from the same token's returned guest state. The source declares the field as `u64`. Native and KRS use the same two-limb encoding for the 64-bit storage value.
The peer check compares argument positions, token index, process index, field name and these storage operands. Both structured observations use the existing fixture transport cell.

The parent's replay comparison separately checks execution through the pinned interleaver and Quint.
This leaf stops before proof generation, artifact trace commitments and transaction finalization.
A detached entry lacks the owner required by the transaction token input format.
The attached transfer still requires a detach transition in the pinned replay vocabulary.

Run from `semantics/starstream-krs` with `KRS` configured.

```sh
cargo build --offline --locked --manifest-path integration/kink/handoffs/native-ledger-oracle/Cargo.toml
bun progress.ts run integration integration/kink/loaded-token-replay/entry-storage compare --locked --jobs 1
```

`STARSTREAM_NATIVE_LOADED_TOKEN_ORACLE` may select an independently pinned copy of the native observer.
