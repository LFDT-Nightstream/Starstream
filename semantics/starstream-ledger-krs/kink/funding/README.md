# Decoded admin funding and account reads

The `funding` definition starts after envelope authentication and recipient key validation.
It receives the authenticated signer list, the admin key and separate admin nonce, the keyed account map, and the ordered block actions.
Every successful funding request requires exactly one authenticated signer, the admin, and a strictly increasing admin nonce.
It creates a missing recipient with transaction nonce 0 or preserves that nonce on an existing recipient.
It credits the balance by saturating at `u64::MAX`.
A successful credit appends exactly one logical block action with the requested amount.
The block height is the length of that list, `0` for a ledger without blocks.
Block positions start at 0, like the native ledger, where each admitted envelope, including those a ledger starts from, is its own block.

The native oracle, built from the checkout, uses in-memory native ledger handlers and the SDK requests from `starstream-ledger/tests/ledger.rs::http`. [Native revision](../../../starstream-krs/native-revision.ts)
It reads admin nonce, account nonce, account balance, height and blocks through the native wRPC handlers.
Each occupied block must contain the exact envelope sent for the action it normalizes.
The account remains absent after the original unfunded publication refusal.
The missing-account KRS case checks that decoded account lookup.
The original funding requests credit 9021 at admin nonce 1 and 1000 at admin nonce 2.
Repeating admin nonce 1 preserves all state.
The publication fee refusal advances the account transaction nonce to 1 before the top-up.
The top-up preserves that nonce.
The final account read returns balance 0 and transaction nonce 2 after successful publication, while admin nonce independently remains 2.
Initial missing blocks 0 and 1, the initial funding block, the publication block, and the absent next block use their real native responses.
An authored native control tests saturation with an exact starting balance of `18446744073709551610` and a credit of 10.

The account map carries full records with nonce and balance.
`account-inputs.ts` passes the authoritative account map directly to publication with its publisher key, and projects the updated records into submission's `ACCOUNT_NONCES`.
Publication returns the updated account map and an absent publisher leaves that map unchanged.
`verify-handoff.ts` actually runs the original Score funding and publication transitions in order using that handoff.
It supplies the resulting nonce and actual ordered block list to the existing adapted submission fixture.
The block-read comparison seeds the complete action list from the native observer, including the published Score digest.
The original transport and exact signed envelope representation are native observations.
The exact unfunded publication has its own native peer and independent query in `kink/publication/score-http`.

## Reproduce

Use the native publication observer and existing original Score publication case data.
Run from `semantics/starstream-ledger-krs` with `KRS` configured.

```sh
bun kink/publication/build-native.ts
bun kink/funding/prepare.ts
"$KRS" kink emit --corpus kink/funding
"$KRS" kink compare --corpus kink/funding --locked --jobs 1
"$KRS" kink query --corpus kink/funding --locked
bun kink/funding/verify-handoff.ts
```

## Coverage and mutation checks

All 15 programs were comparable under Tier 1.
The run covered 75 of 141 obligations across the funding definition and its imported terms.
There were 16 covered rewrite-rule obligations, 44 covered requirements, and 15 covered syntax obligations.
The Tier 1 report is a separate run receipt.
The mutation verdicts and their witnesses are saved in [the KINK lock](kink.lock).

| Mutation | First witness |
| --- | --- |
| `new-account-inherits-admin-nonce` | `cases/first-funding.toml` |
| `credit-resets-existing-transaction-nonce` | `cases/top-up.toml` |
| `allow-equal-admin-funding-nonce` | `cases/reused-admin-nonce.toml` |
| `allow-balance-above-u64` | `cases/saturating-credit.toml` |
| `omit-funding-action` | `cases/first-funding.toml` |
| `allow-non-admin-funding` | `cases/authenticated-non-admin.toml` |
| `allow-first-of-multiple-funding-signers` | `cases/authenticated-multiple-signers.toml` |

## Funding authority

Both authored controls start with the actual native funding of 9021 at admin nonce 1.
They request another credit of 1000 at admin nonce 2.
One request uses the SDK envelope with a valid signer other than the admin.
The other uses a canonical COSE_Sign envelope with the admin first and a second verified signer.
The native handler returns HTTP 403 with the non-admin key in the first case and HTTP 400 with signer count 2 in the second.
The native and KRS results preserve the account nonce and balance, admin nonce, and the exact existing block history.

A third native control sends the same funding payload in an unsigned COSE_Sign envelope.
The native `read_envelope` returns `SignatureMissing` before funding dispatch and HTTP returns 400.
The native observer checks that the funding state remains unchanged.
The KRS rule for zero signers is an abstract decoded-input guard. The native comparison exercises its reachable two-signer branch.

```sh
kink/publication/generated/observe-publication --funding-authority </dev/null
```

## Verification commands

```sh
"$KRS" kink coverage --corpus kink/funding --tier 1 --output json
"$KRS" kink run --corpus kink/funding --locked --jobs 1 --compile-workers 1
```
