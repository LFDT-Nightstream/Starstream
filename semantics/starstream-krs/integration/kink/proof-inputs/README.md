# Pinned proof inputs

These KINK cases register the inputs for pinned native proof, circuit and tracing selectors at Starstream revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
The target audit checks the input file and manifest digests, including the selected exports.
Each case reuses the corresponding typed stage input facet.
The existing signer-binding and token-replay comparisons retain their own programs and locks.

## Signer and minted-payment proofs

- `pay_to_public_key_spend_proves_the_stored_signer` calls the same native workflow as the signer collection test with proving enabled. The exact workflow yields a `create` output with signer 17 and submits that output's digest and index 0 to `spend`. The proof assertions require the public ledger verifier to accept the spend and reject the same proof after clearing the ledger transaction's required signers. The input file preserves the native format string, including the absence of a final line feed. [Pinned workflow](../../../../../starstream-ledger/tests/proving.rs#L589) · [Stage comparison](../signer-binding/README.md)
- `proving::minted_payment_proof_round_trip` captures the pinned `MINT_PAYMENT` contract at export `mint-payment` and decodes the captured execution without transaction inputs. Its native verification context names `mint-payment` and `send-single-token` in the original component image, with new token 0 and UTXO 0. The proof assertion verifies against the captured transaction statement. The extension file preserves the raw string indentation and omits its initial line feed, which the stage observer supplies when assembling the source. [Pinned verification context](../../../../../starstream-proving-runtime/tests/runtime_e2e.rs#L63) · [Pinned test](../../../../../starstream-proving-runtime/tests/runtime_e2e.rs#L949) · [Stage comparison](../token-replay/README.md)

The target delta records both rows as pending, with exact CI selectors and release commands in the native verification record.
The paired stage comparisons record signer, replay, or circuit satisfiability evidence.
Proof generation, verification and the signer-removal proof rejection still need native proof execution receipts. [CI registrations](../../../../starstream-ledger-krs/kink/statement/native-verification.toml)

## Transaction trace inputs

The transaction manifest binds 13 traced invocations to nine Rust selectors.
It includes all five source and entry variants from the original Quint aggregate, four transaction circuit cases, three proof cases and the one-worker Rayon case.
The generator reads the embedded contract literals from the pinned proving test sources and checks the original Score include.
It reproduces the two-UTXO proof's `spend` source from the pinned template and the original pair of UTXO declarations.
The shared tracing input facet checks the exact source bytes and script export. The circuit, replay and proof assertions retain their own evidence requirements.
[Transaction manifest](transactions/FLOW.toml) · [Target assertion audit](../../../docs/kink-upstream-migration.toml)

## Ledger workflows

`authorized_amount_transactions_prove_and_verify` calls `create`, then independently calls `denied` and `spend` with output 0 of the created transaction.
`coordination_script_transactions_prove_and_verify` calls `example`, then `again` with output 0 of the first transaction.
The pinned harness computes the binary reference from the actual creating transaction.
KINK binds the original source and exact harness selector. The release plan selects the native harness to run the workflow and its proof assertions. [Ledger manifest](ledger-workflows/FLOW.toml)

## Digest circuit inputs

`transaction_digest_rejects_wrong_instance_roots` checks four cases.
It runs the retained and consumed UTXO trace with a changed commitment for each of `Coord(1)` and `Utxo(0)`.
The saved inputs contain the exact physical trace, statement, changed root map and batch size 3.
The fixture exporter takes the native fixture construction and input loop from Git at the reference pin and stops before the verifier call.
To regenerate, emit a Rust source file with `bun integration/kink/proof-inputs/digest/export-example.ts`, then link it with compatible Rust artifacts built from the pinned checkout for `neo_math`, `neo_application`, `p3_field`, `starstream_interleaving_prover`, `starstream_interleaving_spec`, and `serde_json`.
The executable prints each case name followed by a tab and the JSON input. KINK binds those exact bytes, including the large storage and root words.
The rejection assertion still needs a circuit execution receipt. [Digest manifest](digest/FLOW.toml)

From `semantics/starstream-krs`, verify the extracted sources and export registrations:

```sh
bun integration/kink/proof-inputs/generate.ts --check
"$KRS" kink check --corpus integration/kink/proof-inputs/signer
"$KRS" kink check --corpus integration/kink/proof-inputs/minted
"$KRS" kink check --corpus integration/kink/proof-inputs/transactions
"$KRS" kink check --corpus integration/kink/proof-inputs/ledger-workflows
"$KRS" kink check --corpus integration/kink/proof-inputs/digest
bun integration/kink/proof-inputs/run-release.ts --plan
```

The aggregate replay selector in the release plan requires the pinned Quint version from `starstream-interleaving-spec`.
The plan selects the roadmap's completion revision, `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.
The original input registrations retain their reference pin.
The authorized release run supplies separate receipts for the completion revision. [Release assertion audit](../../../docs/proof-assertion-audit.md)
