# External Score dispatch through checked companions

This probe uses the exact rewritten consumer from `starstream-ledger/tests/proving.rs::coordination_script_calls_utxo_from_another_contract` and the exact Score provider at Starstream revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
The pinned native compiler and rewrite regenerate both binaries from the original `examples/score.star` bytes.
The native observation verifies the consumer import's decoded `external-id`, reads the actual resource types from the consumer and provider, and captures the native execution without invoking the prover.

The binding checks the source and both artifact SHA-256 digests.
KRS looks up the provider bytes in the ledger contract registry and the adapter verifies the digest of the returned bytes.
The checker elaborates a fresh companion for each module identity from the original source.
Provider member signatures must match the native export, including the hidden owned UTXO context on the provider constructor.
Consumer signatures must match the original binary import, which presents the constructor without that context.
The adapter rebases only resolved uses of the compatible resource and its members in the checked `example` body.
It retains the provider identity in the returned checkpoint and uses that identity to assemble the transaction output.

Native and KRS agree on zero inputs, one new `score-progress` output attributed to the provider digest, and checkpoint fields `point=1`, `chips=42` and `mult=4`.
The independently observed histories agree on the order and arguments of all three method calls between the coordinator and provider.
They also agree on the six registered provider methods in registration order.
The controls refuse a missing component, bytes that fail the requested digest, and a missing checked provider body before invoking the guest.

A separate native snapshot retains the physical engine trace and storage bytes. The three local controls each have a required refusal snapshot.

The probe executes the checked body from the original source and validates its assignment to these exact native artifacts.
A general binary consumer without a checked companion needs an executable component guest adapter.
A general companion needs independently produced source and binary provenance and a typed resource-linking operation beyond this fixture's single-instance adapter.
Native physical handles, trace commitments, and transaction verification are outside this comparison.

Run from `semantics/starstream-krs` with `KRS` configured.

```sh
STARSTREAM_PINNED_REPO=/path/to/pinned/Starstream \
  bun integration/kink/handoffs/native-ledger-oracle/build-guest-workflow.ts external-score
leaf=integration/kink/ledger-external-score/linked-dispatch
bun "$leaf/prepare.ts"
"$KRS" kink emit --corpus "$leaf"
bun progress.ts run integration "$leaf" compare --locked --jobs 1
```

`STARSTREAM_LEDGER_EXTERNAL_SCORE_ORACLE` can select an existing exact build.
Preparation records the source, binaries, and native compatibility metadata. The KRS observer checks its companions and executes the guest afresh for the required peer. The native subject separately repeats the original execution.
