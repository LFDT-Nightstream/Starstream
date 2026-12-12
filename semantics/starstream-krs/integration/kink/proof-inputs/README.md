# Pinned proof inputs

These KINK cases register the inputs for pinned native proof, circuit and tracing selectors at Starstream revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
The target audit checks the input file and manifest digests, including the selected exports.
Each case reuses the corresponding typed stage input facet.
The existing signer-binding and token-replay comparisons retain their own programs and locks.

## Signer and minted-payment proofs

- `pay_to_public_key_spend_proves_the_stored_signer` calls the same native workflow as the signer collection test with proving enabled. The exact workflow yields a `create` output with signer 17 and submits that output's digest and index 0 to `spend`. The proof assertions require the public ledger verifier to accept the spend and reject the same proof after clearing the ledger transaction's required signers. The input file preserves the native format string, including the absence of a final line feed. [Pinned workflow](../../../../../starstream-ledger/tests/proving.rs#L589)
- `proving::minted_payment_proof_round_trip` captures the pinned `MINT_PAYMENT` contract at export `mint-payment` and decodes the captured execution without transaction inputs. Its native verification context names `mint-payment` and `send-single-token` in the original component image, with new token 0 and UTXO 0. The proof assertion verifies against the captured transaction statement. The extension file preserves the raw string indentation and omits its initial line feed, which the stage observer supplies when assembling the source. [Pinned verification context](../../../../../starstream-proving-runtime/tests/runtime_e2e.rs#L63) · [Pinned test](../../../../../starstream-proving-runtime/tests/runtime_e2e.rs#L949)

The paired stage comparisons record signer, replay, or circuit satisfiability evidence.
Proof generation, verification, and the signer-removal proof rejection require release-mode native proof execution.

## Transaction trace inputs

The transaction manifest binds 13 traced invocations to nine Rust selectors.
It includes all five source and entry variants from the original Quint aggregate, four transaction circuit cases, three proof cases and the one-worker Rayon case.
The generator reads the embedded contract literals from the pinned proving test sources and checks the original Score include.
It reproduces the two-UTXO proof's `spend` source from the pinned template and the original pair of UTXO declarations.
The shared tracing input facet checks the exact source bytes and script export. The circuit, replay, and proof assertions retain their own evidence requirements.

## Ledger workflows

`authorized_amount_transactions_prove_and_verify` calls `create`, then independently calls `denied` and `spend` with output 0 of the created transaction.
`coordination_script_transactions_prove_and_verify` calls `example`, then `again` with output 0 of the first transaction.
The pinned harness computes the binary reference from the actual creating transaction.
KINK binds the original source and exact harness selector. The release plan selects the native harness to run the workflow and its proof assertions.

## Digest circuit inputs

`transaction_digest_rejects_wrong_instance_roots` checks four cases.
It runs the retained and consumed UTXO trace with a changed commitment for each of `Coord(1)` and `Utxo(0)`.
The saved inputs contain the exact physical trace, statement, changed root map and batch size 3.
The saved JSON inputs capture the exact physical trace, statement, changed root map, and batch size 3.
The rejection assertion requires release-mode circuit execution.
