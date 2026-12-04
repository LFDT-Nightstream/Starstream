# Verifier-side transaction commitment

This KINK comparison uses the same transaction statement and packed per-instance roots on both paths.
The native peer calls the verifier's `transaction_commitment` at Starstream revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
The KRS peer encodes the records in `starstream-interleaving-krs`.
It sends only its eight-word blocks to the pinned Poseidon2 fold.
The peers compare the digest or the exact refusal category. [Native encoder](../../../../../starstream-interleaving-prover/src/transaction_commitment.rs) · [KRS encoder](../../../../starstream-interleaving-krs/src/transaction_commitment.rs)

The 30 inputs include four original circuit root mutations, the pinned empty-transaction unit input, all 20 variants of the other pinned commitment unit, and five supplementary controls.
The relation audit checks the empty case's four-block fold, plus the 12 native digest inequalities and seven refusal assertions with their source spans and exact fixture hashes.
Agreement for every operand transfers each relation to KRS without rerunning the encoder for each pair.
The empty fixture has a separate KINK pattern for the four literal blocks from the pinned native test. [Relation manifest](fixtures/native-unit/relations.toml) · [Block patterns](../../../../starstream-interleaving-krs/kink/transaction-commitment/PATTERNS.toml)

Circuit attribution to `Unsatisfied::TransactionCommitment` is tracked at the original circuit boundary. [Circuit cases](../transaction-root-digest/README.md)

Run from `semantics/starstream-krs` with `KRS` configured.

```sh
leaf=integration/kink/transaction-commitment
scratch=$(mktemp -d)
export STARSTREAM_DIGEST_BOUNDARY_ORACLE=$(bun integration/kink/transaction-root-digest/build-native.ts /path/to/pinned/Starstream "$scratch")
bun progress.ts run integration "$leaf" compare --jobs 2 --locked
bun "$leaf/audit-unit.ts"
```

Run `audit-unit.ts --native-only` to verify the pinned unit relations against the observer alone.
