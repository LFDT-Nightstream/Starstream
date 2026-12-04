# Commitment validation and records

The verifier accepts a transaction statement and a map from packed owner IDs to event roots.
Native `TraceCommitments` keys are `u32`. The low two bits select the owner kind and the high 30 bits hold the local index.
The KRS keys are arbitrary integers, so the verifier checks each supplied key against the native packed domain.
The separate allocation check still requires complete consecutive ranges beginning at UTXO and token index 0 and coordinator index 1.
A key for the maximum UTXO index is representable and fails the allocation check when the preceding slots are absent.
[Native packing unit](../../../../starstream-interleaving-prover/src/ivc_state.rs#L214) · [Native commitment](../../../../starstream-interleaving-prover/src/transaction_commitment.rs#L89)

The five native refusal comparisons exercise that allocation gap plus noncanonical words in an event root, UTXO input storage, token input storage, and UTXO output storage.
The storage controls change one field word of the [token and duplicate-methods statement](../../../starstream-krs/integration/kink/transaction-commitment/fixtures/token-and-duplicate-methods.json), whose signer list does not enter the commitment.
The native verifier and KRS both report `TransactionCommitment` for all five.
Native transport excludes the negative and overflowing packed IDs and the out-of-range method word. Three KRS pattern cases check those typed input boundaries.
The observer runs Starstream revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.

Validation traverses list heads and tails. An empty collection ends the traversal without an indexed read.
The five former termination flips are absent from this definition. The earlier flips inverted the empty case into a list or map lookup and left definedness undecided.
Five authored omission mutations now test the corresponding semantic faults by dropping validation of one input, output, root, token input, or method selector.
The lock covers all 177 Tier-one obligations and distinguishes all 19 current automatic flips.
All nine authored mutations are killed. [Lock](kink.lock)

The sibling integration corpus compares complete digests derived from KRS's emitted blocks. [Digest comparison and native observer build](../../../starstream-krs/integration/kink/transaction-commitment/README.md)

Run from `semantics/starstream-interleaving-krs` with `KRS` and the sibling integration's `STARSTREAM_DIGEST_BOUNDARY_ORACLE` configured.

```sh
leaf=kink/transaction-commitment
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --locked
"$KRS" kink query --corpus "$leaf" --locked --no-explain
"$KRS" kink run --corpus "$leaf" --locked
"$KRS" kink coverage --corpus "$leaf" --locked
```
