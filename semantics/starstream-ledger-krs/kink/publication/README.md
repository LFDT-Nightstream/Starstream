# Publication of validated components

This facet starts with a validated WebAssembly component, its externally computed SHA-256 address and the typed RPC policy result derived from its ordered component inventory. Its inputs include the authenticated publisher key, the authoritative account map, the requested nonce, and the actual signed-envelope length used as the fee. The `rpc-interface` facet produces the policy result. A successful publication has a single modeled transition to the updated account, component registry, and ordered block actions. A validated component rejects an existing digest before looking up the publisher. An absent publisher leaves the account map, registry and block history unchanged. The registry associates the component bytes and typed RPC interfaces with its digest.

The native observer uses the in-memory HTTP handlers and SDK request builders of the ledger built from the checkout. [Native revision](../../../starstream-krs/native-revision.ts) It reads the account nonce, balance, block height and stored component bytes through actual native read handlers. It reads the blocks in order and matches their actual returned envelopes to the funding and publication requests. On success it verifies that the new block contains the exact submitted envelope.

| Case | Witness |
| --- | --- |
| `publish_package_cycle` | Exact pinned raw WAT validates as a component with no top-level exports. Publication returns its digest, installs the submitted bytes, charges the envelope length and advances nonce and height. |
| `publish_unsupported_utxo_method` | Exact pinned compiled `Counter` fails the existing method policy at `counter.link(other)`. The digest is absent. The account and block height stay unchanged. |
| `rpc_get_utxo_wit` | Exact pinned component publishes with `counter`'s two ordered public methods. The observer submits its original output transaction with nonce 3, then reads both WIT media types from that output. It checks the original text assertion and compares the independently decoded binary WIT signatures with the typed published interface. Account and height observations are taken immediately after publication. |
| `fee-after-nonce` | An authored request with nonce 2 and available balance 1 returns 402. The nonce advances. The component and block are absent, and balance stays at 1. |
| `nonce-before-fee` | The same underfunded account requests nonce 0, equal to its current nonce. Native returns the nonce error first and leaves state unchanged. |
| `duplicate-before-nonce` | A fresh funded account successfully publishes once at nonce 2. Repeating the same publication at nonce 2 returns the duplicate-digest error first. The registry, account and block height stay unchanged. |

The source selectors are in the checkout's `starstream-ledger/tests/ledger.rs`. The `rpc-interface` fixtures compile the same component sources at their pinned revision. The three authored controls reuse the exact package-cycle component and real signed SDK input. The RPC read comparison uses an actual native transaction and GET to observe the stored interface. The KRS publication facet compares the stored typed interface, component bytes, result, account map and ordered block actions. The follow-up native transaction and the WIT text/encoding checks are separate from that KRS transition.

Native socket transport, SDK error wrapping, COSE verification, Wasm validation, digest calculation, and the native block envelope representation are external to this model.

## Reproduce

Use `KRS` pointed at the configured executable and `wasm-tools` for component and WIT decoding. Prepare the pinned native component fixtures with the builder under `kink/rpc-interface`. The publication native observer builds from the checkout and uses only the client, HTTP and server features. Set `CARGO_TARGET_DIR` to reuse a warmed Cargo target.

```sh
bun kink/publication/build-native.ts
bun kink/publication/generate.ts
"$KRS" kink emit --corpus kink/publication
"$KRS" kink compare --corpus kink/publication --locked --jobs 1
"$KRS" kink query --corpus kink/publication --locked
"$KRS" kink run --corpus kink/publication --locked --jobs 1
```

Set `STARSTREAM_NATIVE_PUBLICATION_ORACLE` to use an already built executable. Each comparison calls the native handlers with the supplied component bytes.

| Mutation | First witness |
| --- | --- |
| `omit-stored-public-interface` | `cases/rpc_get_utxo_wit.toml` |
| `roll-back-nonce-on-insufficient-fee` | `cases/fee-after-nonce.toml` |
| `check-nonce-before-duplicate-digest` | `cases/duplicate-before-nonce.toml` |
| `check-fee-before-nonce` | `cases/nonce-before-fee.toml` |
| `omit-published-block` | `cases/publish_package_cycle.toml` |
