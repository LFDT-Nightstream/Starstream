# Cardano context read rejection

Both subjects use the existing `context.star` source. One case exhausts the native fixture queue on the slot read. The other exhausts it on the first height read of a later invocation. The observer checks the specific host error returned by native Wasmtime before publishing the corresponding guest trap to KINK. [Source](../context.star) · [Native fixture](../../../../starstream-runtime/tests/common/mod.rs)

The KRS embedding supplies the matching successful reply and an explicit failure for request 1. The patterns check the request and reply IDs, WIT operations, and the invocation frame where the trap occurs. The later-invocation pattern also checks the first frame's successful return. The native failure response contains the error for the failed operation and no trace of the completed invocation. [KINK flow](FLOW.toml) · [Patterns](EXPECTATIONS.toml)

A third case passes a boolean as the slot result. The KRS guest records the reply and traps with `invalid-host-result`. The native fixture adapter rejects the boolean during queue decoding with `expected an i64 Cardano response`. Each observation has its own check. Two authored mutations check the distinction in either direction between a wrong result type and an explicit host failure. [Native observer](observe-native.ts) · [Mutations](MUTATIONS.toml) · [Lock](kink.lock)

Run from `semantics/starstream-krs` with `KRS` and the native oracle configured.

```sh
leaf=../cardano-ledger-krs/kink/host-rejection
bun "$leaf/generate.ts"
bun "$leaf/observe-native.ts" --check-wrong-type
"$KRS" kink emit --corpus "$leaf"
bun progress.ts run cardano-ledger-krs "$leaf" compare --locked
bun progress.ts run cardano-ledger-krs "$leaf" query --locked --full --no-explain
bun progress.ts run cardano-ledger-krs "$leaf" run --locked --compile-workers 1 --jobs 1
bun progress.ts run cardano-ledger-krs "$leaf" coverage --tier 1 --depth 1
```
