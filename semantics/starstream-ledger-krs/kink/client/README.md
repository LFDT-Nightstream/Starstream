# Ledger client cases

The inputs come from the standalone [native ledger observer](../../../starstream-krs/integration/kink/handoffs/native-ledger-oracle/Cargo.toml) and [shared handoff flow](../../../starstream-krs/integration/kink/handoffs/FLOW.toml).
The two captured setup snapshots include the native storage, method hashes, and module state.
The return cases use the observed survivor, its encoded storage and capability set, and the emitted application event.
Their assembly inputs omit the previous-input index, which the client computes from the hydrated handles.
The inputs use fixture-local handles 12 and 5.
The preparation case requests the same snapshots in descending reference order.
The native observation used for the surviving output projects its module state away, so the returned assembly fixture supplies an empty module list.
The trap uses the captured unreachable trap.
The export mismatch changes the expected export for the first captured input.

From the ledger KRS workspace, run:

```sh
krs kink check --corpus kink/client
krs kink query --corpus kink/client
```
