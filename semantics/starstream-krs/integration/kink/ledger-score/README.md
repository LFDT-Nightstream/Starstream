# Score coordination through the ledger client

The two cases use the exact sources, invocation order, and fresh stores of the original non-proving tests at the pinned Starstream revision. The restored case adds the original `update` and `end` scripts. Both calls load the same original output at index `0`. [Original selectors](../../../../../starstream-ledger/tests/proving.rs)

The pinned observer calls the native ledger client with `prover = None`. The KRS observer checks the source, runs the same exports, prepares the saved reference through the standalone ledger client, supplies the checked checkpoint to the guest, and assembles the returned transaction.

The required peer compares zero consumed inputs, one output, and two instance traces on creation. On update it checks consumption of the original reference, continuation via input `0`, changed storage, identical method availability, two instance traces and a statement with one input and one output for UTXO `0`. The `end` branch emits only `score/finish(168)` from the original snapshot. Both assembled transactions carry the exact packed bytes `a801`. The KRS statement observation comes from feeding independently produced guest events to the existing native interleaver. Published component digests, physical storage bytes, independent interleaving rules and proof execution are separate boundaries.

Run from `semantics/starstream-krs` with `KRS` configured. `STARSTREAM_PINNED_REPO` can select a prepared archive. The builder checks its source files against the pinned Git blobs. `STARSTREAM_LEDGER_SCORE_ORACLE` and `STARSTREAM_SCORE_INTERLEAVER` can select prebuilt observers.

```sh
leaf=integration/kink/ledger-score
bun "$leaf/observe.ts" --materialize
bun integration/kink/handoffs/native-ledger-oracle/build-guest-workflow.ts score
"$KRS" kink emit --corpus "$leaf"
bun progress.ts run integration "$leaf" compare --locked --jobs 2
```
