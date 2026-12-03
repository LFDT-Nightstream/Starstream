# Input setter kind admission

Both observers use the inline `Holder` and `MyToken` declarations from the pinned native test.
The fixture preserves the declaration text with the Rust string's outer indentation removed. [Native selector](../../../../../starstream-proving-runtime/tests/runtime_e2e.rs#L297) · [Source fixture](holder-and-token.star)

The native observer compiles the fixture as a component and calls `prepare_verification` with the two input exports.
The KRS observer elaborates the same source and runs checked input preparation with zero guest actions.
It supplies a typed UTXO snapshot and a declared token input, using the storage of the declaration selected for each slot.
The valid pair produces one UTXO load and one token load.
For the wrong kinds, the observer requires a refusal at the corresponding input check.
All three KRS cases require an empty application event log and allow load events only for inputs with the correct kind.

| UTXO slot | Token slot | Native preparation | KRS preparation |
| --- | --- | --- | --- |
| `Holder` | `MyToken` | Prepared | Prepared |
| `Holder` | `Holder` | Wrong resource kind | `invalid-token-input` |
| `MyToken` | `MyToken` | Wrong resource kind | `invalid-resource-storage` |

The peer compares admission, and the native snapshot records the native diagnostic.
The KRS reason for a token in the UTXO slot comes from the linked resource restoration rule.
The comparison ends at input preparation, before execution and finalization. [KRS observer](observe-krs.ts) · [Native observer](../handoffs/native-ledger-oracle/src/input_setter_kinds.rs)

Run the exact selector from Starstream revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.

```sh
cargo test --locked --release -p starstream-proving-runtime --test runtime_e2e \
  -- --exact verification_preparation_rejects_wrong_setter_kind
```

Build the native observer and run KINK from `semantics/starstream-krs/` with `KRS` configured.

```sh
cargo build --offline --locked --manifest-path integration/kink/handoffs/native-ledger-oracle/Cargo.toml
bun progress.ts run integration integration/kink/input-setter-kinds compare --locked
```
