# Transaction root digest inputs

These four programs use the original registered retained and consumed inputs of `transaction_digest_rejects_wrong_instance_roots` at Starstream `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`. [Pinned selector](../../../../../starstream-interleaving-prover/tests/transaction_conformance.rs#L425) · [Registered inputs](../proof-inputs/digest/FLOW.toml)

The native observer reconstructs the original fixture and calculates its canonical per-owner event chains.
It reads the supplied trace, statement and changed root map, then checks that exactly one first-word bit differs at the recorded owner.
It independently reassembles the transaction from the per-instance traces and the statement's preloaded methods.
The two root maps produce different results from the pinned `transaction_commitment` function on the same statement.
Use `--detail` to inspect the changed typed owner, both exact roots and both aggregate digests.

Quint replays the supplied trace against the same statement and derives typed event owners from its successive states.
The peers compare every event's owner, including the owner of the input storage event when its UTXO is later consumed, and they compare the final lifecycle and output slots.
Quint's logical transition interface receives the trace and statement. The event-chain comparison and digest calculation run in the native observer.
The original circuit assertion at batch size 3, including attribution to `Unsatisfied::TransactionCommitment` instead of a semantic rejection, remains pending.

## KRS commitment boundary

The sibling interleaving facet encodes the same statement and packed owner roots into padded eight-word blocks.
The KRS comparison folds those blocks with the pinned primitive and compares the result to the verifier's digest.
That comparison also exercises the original root mutations for retained and consumed UTXOs. [Commitment corpus](../transaction-commitment/README.md)

## Run the comparison

Run from `semantics/starstream-krs` with `KRS` configured and pinned Quint installed.
The builder uses the pinned source archive and its local Cargo dependency cache.

```sh
leaf=integration/kink/transaction-root-digest
scratch=$(mktemp -d)
export STARSTREAM_DIGEST_BOUNDARY_ORACLE=$(bun "$leaf/build-native.ts" /path/to/pinned/Starstream "$scratch")
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 1 --locked
```
