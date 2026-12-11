# Spinner through the live ledger RPC route

The native observer, built from the checkout, publishes the original Spinner component, submits its original nonce-3 transaction, and invokes the three methods on output 0. The real wRPC handler returns separate 422 errors for fuel exhaustion and explicit `error`, followed by getter bytes `00`. The native ledger returns the exact original submitted transaction.

The KRS observer runs funding, component admission, transaction submission, and live RPC interface lookup before invoking the independently checked guest. It matches the selected output's storage and method hashes against the guest's original checkpoint. The guest checks that `spin` reaches a repeating configuration, `fail` traps, and a fresh restore returns `U64(0)`. The ledger comparison preserves the decoded physical snapshot. Fuel accounting and HTTP response formatting remain native observations.

From `semantics/starstream-krs`, configure `KRS` and use the exact pinned archive for the Spinner component as described in the parent corpus.

```sh
bun integration/kink/ledger-rpc-trap/build-native.ts /path/to/prepared/pinned/core
bun ../starstream-ledger-krs/kink/publication/build-native.ts
leaf=integration/kink/ledger-rpc-trap/live
bun "$leaf/prepare.ts"
"$KRS" kink emit --corpus "$leaf"
bun progress.ts run integration "$leaf" compare --locked --jobs 2
```
