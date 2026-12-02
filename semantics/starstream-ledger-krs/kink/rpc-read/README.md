# Resolve a live output's RPC interface

`GetRpcInterface(OutputRef)` validates the reference and reads the ledger's live-output index.
The index has the same `Map<OutputRef, LiveOutput>` shape and values that submission emits after applying a transaction.
The live snapshot supplies the contract digest and instance name.
The digest selects the published record in the shared component registry, and the name selects its typed RPC interface.
`GetInput` continues to read the historical transaction or genesis snapshot.
`GetContract` returns its component bytes from the shared registry entry.

The original positive uses `starstream-ledger/tests/ledger.rs::rpc_get_utxo_wit` at `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
The registry comes from the KRS [publication case](../publication/cases/rpc_get_utxo_wit.toml).
The pinned observer uses actual SDK requests with the original admin key, network, publication nonce and output transaction.
It checks the full admitted transaction against the submitted transaction through native wRPC.
The fixture generator admits that same transaction in KRS, then passes the emitted live map and published history to the read facet.
The KRS state for the spent case comes from admitting the follow-up spend with the previous submission's state.

| Case | Observation |
| --- | --- |
| `rpc_get_utxo_wit` | Index 0 of transaction `638f90b96c39252c7ae7fddc3ead15a17b8def472a97f740e0529b09697fbd75` resolves to the ordered `counter` methods `get` and `set`, with their exact parameter and result types. |
| `missing-output` | Index 1 is absent in the same transaction and yields UTXO-not-found. |
| `missing-contract` | An authored live output names an unpublished digest and yields contract-not-found. |
| `missing-instance` | An authored live output names `absent` in the published contract and yields a missing-instance refusal. The KRS query checks the instance name in the result. |
| `spent-output` | The same original reference is spent by an accepted nonce-4 transaction. UTXO-not-found agrees with native even though the original output remains in the published transaction. |

The typed comparison decodes the actual binary WIT response from the output served by native in-memory HTTP.
The observer also checks the original WIT text separately.
Socket transport and the text and binary encodings remain native observations.

## Reproduce

Use the extended pinned observer built by [the publication corpus](../publication/README.md).
The flow reads the native executable through `STARSTREAM_NATIVE_PUBLICATION_ORACLE` or publication's generated default path.

```sh
bun kink/rpc-read/generate.ts
"$KRS" kink emit --corpus kink/rpc-read
"$KRS" kink compare --corpus kink/rpc-read --locked --jobs 1
"$KRS" kink query --corpus kink/rpc-read --locked
"$KRS" run --package starstream-ledger-krs --definition read --case kink/rpc-read/checks/historical-after-spend.toml --output end
```
