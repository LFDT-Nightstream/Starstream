# Starstream ledger KRS

This workspace models the repository’s native Starstream ledger.
The `read` definition consumes decoded output references and contract digests.
It returns either a UTXO snapshot, component bytes, or a lookup failure.

The lookup follows the [native ledger client](../../starstream-ledger/src/client/http/mod.rs#L271).
The client reads the published transaction or genesis outputs by index.
Submission separately uses the server’s live output set and coroutine tip index.
A ledger client may therefore load published state that the server later refuses as a spent input. [Native submission and publication](../../starstream-ledger/src/server/http/mod.rs#L375)

The [snapshot terms](src/snapshot.rs) carry storage bytes, method hashes, module state, and any previous-input index from the [native transaction output](../../starstream-ledger/src/lib.rs#L101).
The coordination-script host uses that state to prepare guest resource handles. [Native coordination-script call](../../starstream-ledger/src/client/runtime/mod.rs#L177)
Starstream KRS continues to own guest interpretation, and each ledger host owns lookup and submission. [Architecture map](../starstream-krs/docs/architecture.html#transaction-mode)

The [read corpus](kink/FLOW.toml) specifies successful genesis and transaction resolution and distinct failures for a missing transaction and a missing output.
The [submission definition](src/submit.rs) covers the decoded admission and commit boundary.
It checks input uniqueness, live input availability, genesis authorization, and continuation identity before committing.
A continued output preserves the original coroutine reference while the tip moves to the new output.
A rejected submission leaves the published outputs and live state intact. [Submission corpus](kink/submit/FLOW.toml)

The submission input supplies the decoded digest and the result of authorization for genesis inputs.
Envelope decoding, canonical digest validation, proof verification, ledger events, and comparison against the native server remain open.
