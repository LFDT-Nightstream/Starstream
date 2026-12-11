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

The [linked coordination capture](../../../starstream-krs/integration/kink/ledger-coordination/README.md) supplies the proof-free digest, contract identity, export, method selector and physical storage for output 0 of `example`.
The direct preparation case uses those observations to restore the output for the same input reference.
The snapshot projection leaves module state empty.
Nearby cases cover a missing transaction, an absent output position, a malformed digest and an out-of-range position.

The assembly controls check duplicate hydrated and continuing handles and reject a changed continuation export.
The run observes the computation cell along with the result so KINK can classify a finished or refused end.
All 24 case expectations and 25 pattern obligations hold, and all ten authored mutations are killed.
One pattern compares both prepared outputs with the native-captured input snapshots, including each complete module state.
The authored width controls exercise negative and overflowing transaction output indices and an overflowing previous-input index.
The positive continued snapshot preserves its previous-input index 0 through preparation.
These cases use the `u32` and `option<u32>` fields of the completion-target WIT contract. [Ledger WIT](../../../../starstream-ledger/wit/ledger.wit)

Tier-one coverage records 151 of 180 obligations.
The client selects the snapshot projection, and the read facet owns lookup through full published transactions.
Negative lookup indices stop at the common reference check before reaching the list-indexing rules. [Evidence](evidence.toml) · [Shared lookup](../../src/lookup.rs)

From the ledger KRS workspace, run:

```sh
krs kink query --corpus kink/client --lock kink/client/kink.lock --locked
krs kink run --corpus kink/client --jobs 2 --compile-workers 2 --locked
krs kink coverage --corpus kink/client --tier 1
```
