# Pinned proof inputs

These KINK cases register the source and selected entry points of two CI-only native proofs at Starstream revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
The target audit checks the input file and manifest digests, including the selected exports.
Each case reuses the corresponding typed stage input facet.
The existing signer-binding and token-replay comparisons retain their own programs and locks.

- `pay_to_public_key_spend_proves_the_stored_signer` calls the same native workflow as the signer collection test with proving enabled. The exact workflow yields a `create` output with signer 17 and submits that output's digest and index 0 to `spend`. The proof assertions require the public ledger verifier to accept the spend and reject the same proof after clearing the ledger transaction's required signers. The input file preserves the native format string, including the absence of a final line feed. [Pinned workflow](../../../../../starstream-ledger/tests/proving.rs#L589) · [Stage comparison](../signer-binding/README.md)
- `proving::minted_payment_proof_round_trip` captures the pinned `MINT_PAYMENT` contract at export `mint-payment` and decodes the captured execution without transaction inputs. Its native verification context names `mint-payment` and `send-single-token` in the original component image, with new token 0 and UTXO 0. The proof assertion verifies against the captured transaction statement. The extension file preserves the raw string indentation and omits its initial line feed, which the stage observer supplies when assembling the source. [Pinned verification context](../../../../../starstream-proving-runtime/tests/runtime_e2e.rs#L63) · [Pinned test](../../../../../starstream-proving-runtime/tests/runtime_e2e.rs#L949) · [Stage comparison](../token-replay/README.md)

The target delta records both rows as pending, with exact CI selectors and release commands in the native verification record.
The paired stage comparisons record signer, replay, or circuit satisfiability evidence.
Proof generation, verification and the signer-removal proof rejection still need native proof execution receipts. [CI registrations](../../../../starstream-ledger-krs/kink/statement/native-verification.toml)

From `semantics/starstream-krs`, verify the extracted sources and export registrations:

```sh
bun integration/kink/proof-inputs/generate.ts --check
"$KRS" kink check --corpus integration/kink/proof-inputs/signer
"$KRS" kink check --corpus integration/kink/proof-inputs/minted
```
