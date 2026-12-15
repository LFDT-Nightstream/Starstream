# Spinner suspension and trap recovery

The corpus uses the verbatim `rpc_trap` source from `starstream-ledger/tests/ledger.rs` at `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`. The historical census uses the same source and seeds genesis with its constructor output. The target harness publishes the contract and creates the output in a transaction.

Both observers run `create` and save its one live Spinner at point 1 with `n = 0` and methods `get`, `spin`, and `fail`. They restore the same saved output separately for each method. Wasmtime consumes the original test's 1,000,000-instruction fuel budget during `spin`. The KRS guest reaches the same complete machine configuration at two consecutive `repeat-while` checkpoints. This concrete cycle establishes that the guest can continue indefinitely. The two observers compare whether `spin` returns at their respective execution boundaries.

Wasmtime reports unreachable for `fail` and the KRS guest reports `explicit-error`. A fresh restore returns typed `U64(0)` from `get` and retains the suspension. The live-output leaf composes this witness with the original ledger admission and lookup. Its native observer, built from the checkout, checks both wrapped HTTP 422 errors and the exact wRPC getter bytes. [Live ledger RPC](live/README.md) · [While AST corpus](../../../syntax/kink/empty-while/README.md)

```sh
leaf=integration/kink/ledger-rpc-trap
bun "$leaf/build-native.ts" /path/to/pinned/Starstream
"$KRS" kink emit --corpus "$leaf"
bun progress.ts run integration "$leaf" compare --locked --jobs 2
```

The native builder uses the prepared target archive from the native core census and the original runtime test host. `STARSTREAM_SPINNER_ORACLE` may select an existing build of the observer. [Native baseline](../../../docs/native-baseline.toml)
