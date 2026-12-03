# Token resource bindings

Both cases start from real native Wasmtime captures and canonical KRS guest executions.
The native and KRS traces run through the pinned Quint verifier.
The observer reads the verifier's emitted ITF state immediately after the token setter and callback entry.
The snapshots retain the native handle numbers.
The peer compares the resolved resources so the two runtime representations can use different local aliases.

## Loaded token entry

The fixture reuses the signed payment setup.
The original payment script attaches the original token, then the confirmation script reloads the UTXO and token as transaction inputs. [Signer and token statement](../signer-token-statement/)

After the token setter, `resource_resolver` maps the entry coordinator's UTXO and token handles to UTXO 0 and token 0.
The loaded token's owner is UTXO 0.
The invalid comparison inserts an `Attach` at script entry using those same source-derived handles.
Quint rejects at that `Attach` because the token already has an owner.
This checks the transaction replay rule for a token that still has an owner. [Pinned input binding and owned-token cases](../../../../../starstream-interleaving-spec/spec/test.qnt#L22)

## Detached token attachment

The original `send_single_token` script receives a detached token and calls its attachment callback using the newly created payment UTXO. [Loaded token callback](../loaded-token-replay/)

The state immediately after `EnterAttach` identifies token 0 as the current process and UTXO 0 as its owner.
The callback process's destination handle resolves to that same UTXO.
The owner is retained after the callback returns and the coordinator receives its result.
Changing only the advertised interface rejects at `EnterAttach`.
Repeating the recorded `Attach` after the result rejects at the repeated call. [Pinned callback and interface cases](../../../../../starstream-interleaving-spec/spec/test.qnt#L33)

The attached-input transfer corpus covers detach and attach at the runtime callback boundary.
The pinned replay model still lacks a detach transition. [Attached input transfer](../loaded-token-transfer/)

Run the four pinned selectors from `starstream-interleaving-spec/` at revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.

```sh
./node_modules/.bin/quint test spec/test.qnt --main replay_trace \
  --match '^test_(token_load_binds_root_handle|attach_binds_owner_across_callback|attach_rejects_a_different_token_interface|attach_requires_detach_for_a_ledger_input)$' \
  --backend=typescript --verbosity=3
```

Rebuild the scoped oracles and run the KINK corpus from `semantics/starstream-krs/`.

```sh
cargo build --offline --locked -p starstream-krs --features native-oracle --bin starstream-native-oracle
cargo build --offline --locked --manifest-path integration/kink/handoffs/native-ledger-oracle/Cargo.toml
bun progress.ts run integration integration/kink/token-bindings compare --locked
```
