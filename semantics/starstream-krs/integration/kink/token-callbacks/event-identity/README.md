# Token mint and burn event identity

The pinned `call_token_mint` Rust test compares four emitted events by ABI, name, and value.
This projection uses the original zero-argument script and verifies its exact source bytes before running either observer. [Original test](../../../../../../starstream-runtime/tests/token_mint_burn.rs)

The pinned host token observer invokes the original coordinator and checks the physical native resource table, output list and runtime stacks.
It reads each event's component ABI and name and requires its actual `Val::U64` carrier.
KRS requires the matching checked `U64` signature, a unit return, and empty pending invocation, continuation and effect state.
The KRS checker resolves the source event to its module and ABI owner, and the interpreter preserves that identity in the guest trace.
The scoped `typed-ast:event-interface` projection applies the shared component naming rule to each resolved identity.
Both observers compare the ordered event vector.
The parent corpus still compares event names and values, and the output-count leaf independently compares UTXO outputs. [Parent corpus](../README.md) · [Output count](../outputs/README.md)

Run from `semantics/starstream-krs` with `KRS` and the pinned host-token native observer configured.
Set `STARSTREAM_NATIVE_HOST_TOKEN_MINT_ORACLE` to reuse its updated executable.

```sh
bun interpret/kink/token-host-mint/build-native.ts
flow=integration/kink/token-callbacks/event-identity
"$KRS" kink emit --corpus "$flow"
"$KRS" kink compare --corpus "$flow" --jobs 1
"$KRS" kink compare --corpus "$flow" --locked --jobs 1
```
