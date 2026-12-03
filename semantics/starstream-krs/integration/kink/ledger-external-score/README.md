# Original external Score component lookup

This corpus follows `starstream-ledger/tests/proving.rs::coordination_script_calls_utxo_from_another_contract` at revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`. The pinned observer compiles the original Score source, rewrites the consumer's UTXO import with an `external-id`, and runs the coordination script without a prover.

The required lookup peer compares the request entering the ledger read boundary, the digest of the bytes returned, and their length. Both sides request `2d20c7de85815c0a6ead182df326a94b8c0293caccbd5a5f564802d9095cfd6e` and return the original 9,886-byte component. The KRS observer derives the provider's typed RPC interface and resolves the request against its component registry.

The native snapshot records zero inputs, one output attributed to that provider, and decoded execution traces of 10 and 15 steps. These steps come from Wasmtime capture and retain a different representation from the KRS guest events.

The linked-dispatch corpus checks the original imported resource against freshly checked source companions for the exact attested binaries. It compares zero inputs, one output bearing the provider digest, logical storage, and the ordered caller and provider histories. Missing or mismatched provider bytes and a missing checked provider body fail the scoped link. A general component guest adapter remains open for binaries without checked source companions. [Exact scoped dispatch](linked-dispatch/README.md)

From `semantics/starstream-krs`, with `KRS` configured, build the observer against an exact pinned Starstream archive. `STARSTREAM_LEDGER_EXTERNAL_SCORE_ORACLE` can select an existing verified build.

```sh
leaf=integration/kink/ledger-external-score
STARSTREAM_PINNED_REPO=/path/to/pinned/Starstream \
  bun integration/kink/handoffs/native-ledger-oracle/build-guest-workflow.ts external-score
bun "$leaf/observe.ts" --materialize
"$KRS" kink emit --corpus "$leaf"
bun progress.ts run integration "$leaf" compare --locked --jobs 2
```
