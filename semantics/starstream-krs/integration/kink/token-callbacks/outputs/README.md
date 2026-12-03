# Token mint and burn output count

The original `call_token_mint` runtime test calls the coordinator with no arguments and asserts that the host has no UTXO outputs.
This peer check executes that call with the exact `token_mint_burn.star` source at Starstream revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`. [Native runtime assertion](../../../../../../starstream-runtime/tests/token_mint_burn.rs) · [Fixture](../../../../../../starstream-to-wasm/tests/inputs/token_mint_burn.star)

The native observer reads the actual output list through the existing `--embedded-test` adapter with output capture enabled.
The KRS observer uses the canonical checked graph and counts the guest's `Create` events. An output still counts if the guest later consumes it.
The parent corpus covers script completion and the ordered event names and values.
Component interface inventory and physical native resource table and stack cleanup are separate observations. [Parent corpus](../README.md)

## ABI-qualified event identity

For the exact pinned invocation, Wasmtime records `my-token-events/test` with values `10`, `1`, `20`, and `1`.
The previous KRS checker published the ABI and event separately and left the owner out of the `Declared` identity sent to the guest.

A scratch probe kept the script and both ABI declarations fixed, with `first_marker` and `second_marker` method signatures in `MyTokenEvents` and `OtherEvents` respectively.
Moving only `event Test(total: u64);` from the first ABI to the second produced byte-identical checked graphs and guest application traces.
Pinned Wasmtime changed every emitted ABI name from `my-token-events` to `other-events`.

The checked handoff now records `AbiEvent { module: "token_mint_burn.star", abi: "MyTokenEvents", name: "Test" }` in the declaration and in each resolved `Emit`.
The interpreter carries that identity through to the guest event alongside the process and values.
The ABI identity corpus uses the shared `ComponentName` rule on that identity and compares the ordered `(abi, name, values)` observations. [ABI identity corpus](../event-identity/README.md) · [Event registration](../../../../typecheck/src/resource_scope.rs) · [Guest event emission](../../../../interpret/src/runtime/call.rs)

## Replay

Run from `semantics/starstream-krs` with `KRS` configured and the native oracle built.
Set `STARSTREAM_NATIVE_ORACLE` to the output-aware native adapter built against the pinned Starstream revision.

```sh
flow=integration/kink/token-callbacks/outputs
"$KRS" kink emit --corpus "$flow"
"$KRS" kink compare --corpus "$flow" --locked --jobs 1
```
