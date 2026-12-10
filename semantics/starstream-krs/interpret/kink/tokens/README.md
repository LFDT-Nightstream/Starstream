# Tokens and ownership

The `declared-token-attach` witness checks and executes the embedded test from the native `token_attach.star` fixture.
It checks minting, the three callback transitions, token storage, and the final owner.
The application events come from token process 0 and match the native sequence `attached(1)`, `detached(0)`, `attached(1)`. [Source fixture](../../../../../starstream-to-wasm/tests/inputs/token_attach.star) · [Native snapshot](../../../../../starstream-to-wasm/tests/snapshots/inputs@token_attach.star.snap)

## Source-declared burns

The `declared-token-burn` case invokes the unchanged native `call_token_mint` export.
The amount read from token storage and returned to the caller is `1`.
The ordered application events match the native test's values `10, 1, 20, 1`, with the second event attributed to the token process. [Source fixture](../../../../../starstream-to-wasm/tests/inputs/token_mint_burn.star) · [Native runtime test](../../../../../starstream-runtime/tests/token_mint_burn.rs)

A `burn fn` takes the token first, then its declared parameters.
The `declared-token-burn-args` case runs the embedded test of the native `token_burn_args.star` fixture, which burns a token with an amount of `3`.
The burn body receives the amount, and the burn and the test both observe the remaining `7`, matching the native snapshot. [Source fixture](../../../../../starstream-to-wasm/tests/inputs/token_burn_args.star) · [Native snapshot](../../../../../starstream-to-wasm/tests/snapshots/inputs@token_burn_args.star.snap)
Arguments that do not match the burn's parameters trap a guest caller and refuse a host burn request, as for mints.
A burn with a parameter that is or holds a UTXO or token handle traps its caller the same way and leaves the token live, as the `burn_with_handle` case in `burn-handle.star` checks with a `Utxo` parameter. The checker does not yet accept token parameters that nest a handle, so the nested case is only reachable from typed input.
The native runtime refuses such a burn earlier: it does not link or look up the declaring token's burn at all, so no call of it runs.

An accepted burn consumes the public handle before the checked body runs.
The body retains access to its own storage while it runs.
The interpreter reserves the consumed identity after either return or trap, and a second burn using that handle fails.
The cases in `burn-handle.star` exercise an attached token, a repeated burn, and a trapping burn body.
The native test host accepts an attached burn and removes the associated owner when the body returns.
The pinned ledger server host rejects burns before invoking the body. [Lifetime fixture](burn-handle.star) · [Native runtime linker](../../../../../starstream-runtime/src/lib.rs#L984) · [Native test host](../../../../../starstream-runtime/tests/common/mod.rs#L303) · [Ledger server host](../../../../../starstream-ledger/src/server/runtime.rs#L113)

## Hydrated tokens

The interpreter loads `TOKEN_INPUTS` after hydrating UTXOs and before invoking an export.
A detached token may enter an execution fixture directly. An attached token input must name an already hydrated UTXO.
A `Declared` input restores a token using its linked checked declaration, a field storage map, a handle, and an owner.
The declaration must resolve to a token, the storage must match its complete typed layout, and the handle must be unused.
`DeclaredTokenLoaded` records those inputs and the assigned index.
The hydration witness invokes `attach_any` with a loaded `MyToken` from the native fixture and observes its callback updating storage from `0` to `1` and emitting `Attached(1)`. [Source fixture](../../../../../starstream-to-wasm/tests/inputs/token_attach.star)

## Imported tokens

The caller uses a `TokenHandle` value. The token state has a distinct index assigned in load order, an interface index, a storage value, and its current owner. The logical handle and the load-order index are both retained in the guest events. [Native token loading](../../../../../starstream-runtime/src/lib.rs) · [Interleaver load and attach witnesses](../../../../../starstream-interleaving-spec/spec/test.qnt)

This slice covers coordination-script transfers and preserves the imported storage supplied by the embedding.
Attachment requires a detached token and a live destination. Detachment checks the supplied live UTXO against the token's current owner.
The `attach-existing` witness checks and invokes a Starstream module whose script takes `Token` and `Utxo` parameters. [Source fixture](attach-from-source.star)
The `pay-to-public-key` witness checks the example source and invokes `send_single_token` with a loaded fixture token whose callbacks are attested empty. It checks the stored recipient and attachment to the new output. [Payment example](../../../../../examples/pay_to_public_key.star)
The guest records `TokenLoaded`, `TokenAttached`, and `TokenDetached` in its instance event list. Their ownership changes follow any source-defined callback's successful return.

The embedding must explicitly attest `Noop` for each imported callback modeled here. The pinned mint and burn fixture includes empty attach and detach bodies. An `Unmodeled` callback traps before changing ownership. Native callbacks can mutate token storage or emit events, so those bodies require a linked token artifact and their own observations. [Empty callbacks](../../../../../starstream-to-wasm/tests/inputs/token_mint_burn.star) · [Native storage-changing callback](../../../../../starstream-proving-runtime/tests/runtime_e2e.rs)
The native `send_single_token_from_storage` witness runs a storage-changing callback across independently linked contracts. The integration corpus owns that comparison.

The imported detach cases query the logical ownership state. The pinned compiler accepts the generic call in its checker and rejects it during Wasm emission. Imported token burns, indexed storage, token release on UTXO retirement, published ledger token assembly, and callback replay remain open.

From `semantics/starstream-krs`, run the corpus using the configured `KRS`.

```sh
bun interpret/kink/tokens/generate.ts
"$KRS" kink emit --corpus interpret/kink/tokens
"$KRS" kink query --corpus interpret/kink/tokens --locked
```
