# Starstream ledger KRS

This workspace models the repository’s native Starstream ledger.
The `read` definition consumes decoded output references, transaction digests, and contract digests.
It returns a UTXO snapshot, published transaction contents, component bytes, or a lookup failure.
Transaction references and contract digests must contain exactly 32 bytes. Output indices and previous-input indices must fit in `u32`. The client checks these constraints before providing a snapshot for guest hydration. [Ledger WIT](../../starstream-ledger/wit/ledger.wit)

The lookup follows the [native ledger client](../../starstream-ledger/src/client/http/mod.rs#L271).
The client reads the outputs of the published transaction by index.
Submission separately uses the server’s live output set and coroutine tip index.
A ledger client may therefore load published state that the server later refuses as a spent input. [Native submission and publication](../../starstream-ledger/src/server/http/mod.rs#L400)

The [snapshot terms](src/snapshot.rs) carry storage bytes, method hashes, module state, any previous-input index, and the attached tokens from the [native transaction output](../../starstream-ledger/src/lib.rs#L146). Each token records its contract, instance, storage, and origin: the mint index of a token minted in this transaction, or the transaction and mint index of a token carried from an earlier one.
The coordination-script host uses that state to prepare guest resource handles. [Native coordination-script call](../../starstream-ledger/src/client/runtime/mod.rs#L177)
Starstream KRS continues to own guest interpretation, and each ledger host owns lookup and submission. [Architecture map](../starstream-krs/docs/architecture.html#transaction-mode)

## Transaction references on the wire

The [wire definition](src/wire.rs) converts the two fields in a native CBOR `TransactionInput` to and from the decoded output reference used by `read` and `client`. Every reference names its transaction: the transaction digest field contains the canonical SHA-256 multihash `12 20` followed by 32 digest bytes. The codec rejects the wrong algorithm or length, truncated or trailing bytes, and nonminimal variable-length integers. The output index must fit in `u32`. [Native transaction input](../../starstream-ledger/src/lib.rs) · [Native digest codec](../../starstream-types/src/digest.rs)

The [wire corpus](kink/wire/FLOW.toml) checks exact decoded references, exact encoded field values, and rejection of malformed fields. The [native comparison test](kink/wire/native-wire.rs) uses the same cases to call the pinned ledger's `TransactionInput` CBOR implementation. The KRS entry point consumes the CBOR field values. Full CBOR message framing and textual multibase identifiers remain outside this facet.

## Constructing a transaction

The [client definition](src/client.rs) specifies the boundary around a backend invocation.
Call it with the `client` facet.

- `Prepare` takes ordered output references together with the artifact and resource export expected for each argument. It resolves the snapshots from the published ledger view and returns `Prepared` in the same order, or refuses the entire plan on missing input or mismatched identity. The embedding restores each prepared snapshot using its selected backend.
- `Assemble` takes the ordered inputs with their backend handles and a guest outcome. A `Returned` outcome supplies surviving handles and backend snapshots, plus ordered application events. The client assigns each surviving input handle its position in the input list and treats fresh handles as new outputs. The backend supplies output order. The client refuses ambiguous handles and changes to a continuing output's artifact or export identity.
- `REQUIRED_SIGNERS` supplies the signer IDs collected by the backend host during the invocation. On successful assembly the client preserves the set of `u64` IDs in the transaction. [Native signer collection](../../starstream-ledger/tests/proving.rs#L669)
- A `Trapped` outcome supplies only the trap kind and produces no transaction. Publication occurs at the subsequent `submit` boundary.

The input and output snapshot storage remains opaque to the ledger client.
The backend can retain its own continuation and storage representation while the client determines order and lineage.
The [client corpus](kink/client/FLOW.toml) uses data from the [native handoff captures](../starstream-krs/integration/kink/handoffs/README.md#interpreting-native-evidence).

The [ledger runtime catalog](wit-bindings.ts) exposes the public-key record and `assert-transaction-signed-by` function from the native guest-facing ledger WIT. The checker uses the record shape for an imported `PublicKey` and the function signature for the typed runtime call. [Ledger runtime diagnostics](../starstream-krs/typecheck/diagnostics-kink/ledger-runtime/FLOW.toml)

## Binding a declared transaction statement

The [statement definition](src/statement.rs) binds assembled transactions to backend-observed declarations. It checks ordered input references and statement outputs against the loaded inputs and stored outputs. It relates lineage, storage commitments, capabilities, and signer IDs while retaining the transaction's application event list. The original two-UTXO handoff cases use commitments observed from the native ledger before proving. [Scope and reproduction](kink/statement/README.md)

## Token ownership boundary

The pinned ledger WIT carries UTXO input references and output snapshots. The ledger client loads a UTXO for each such reference. For a component with a typed token import, the client can resolve the importing component's declared dependency by digest. That lookup supplies executable component code. [Ledger WIT](../../starstream-ledger/wit/ledger.wit) · [Native client loading](../../starstream-ledger/src/client/runtime/mod.rs#L118)

The guest runtime and interleaver own token loading, attaching, and finalization. Their proof statement gives input tokens transaction-local IDs by position, orders output tokens by ID, and associates each token with its owning UTXO and committed storage. The ledger proof bridge supplies empty token lists, so statement binding ignores output tokens. `Prepare` turns each loaded input token minted by the input's transaction into one carried from that transaction, as the native client does before hydration. A snapshot whose token contract or transaction digest is not 32 bytes, or whose mint index does not fit in `u32`, is refused like other width errors. The backend reports the tokens attached to each output in this transaction. A continuing output holds its input's carried tokens followed by those, and assembly refuses an input that ends while holding tokens. The backend's token hooks (mint, burn, attach, detach, and the rule that a minted token ends attached or burned) stay with the guest runtime, and so does refusing a UTXO that ends holding a token attached in this transaction, since the backend reports no snapshot for an ended handle. The wire facet does not decode the CBOR token fields.

Submission refuses a mint index used twice, a carried token that is not held by an input or is carried twice, a carried token with a different contract or instance, and a spent input whose tokens are not all carried. A token's ID is its minting transaction and mint index. Accepted submission maps each output token's ID to the coroutine of the output that holds it, and `getTokenCoroutine` reads that index. Carried tokens may change storage, and a spent input need not be continued, so a token can move to another coroutine. [Native input tokens](../../starstream-ledger/src/client/runtime/mod.rs#L306) · [Native token admission](../../starstream-ledger/src/server/http/mod.rs#L371) · [Native proof statement](../../starstream-interleaving-spec/src/trace.rs#L303) · [Ledger proof bridge](../../starstream-ledger/src/client/runtime/transaction_proof.rs#L221)

## Reading and submitting

The [publication definition](kink/publication/README.md) takes a validated component, its digest, the derived RPC policy result, the payer, and the ordered block history. It looks up the payer in the same account map used by funding. The original Score case receives an absent-account refusal before funding. Successful publication updates nonce and balance, stores the component, and appends its digest to the block history. The package-cycle and unsupported-method cases also compare state against the pinned in-memory ledger.

The [RPC lookup](kink/rpc-read/README.md) uses the live output index produced by submission and the typed component entry stored by publication. The original output resolves to its ordered interface before a spend. The same reference is absent after the spend, while historical reads retain its published snapshot.

The [read corpus](kink/FLOW.toml) specifies successful transaction resolution and distinct failures for a missing transaction and a missing output. `GetTransaction` returns the published contents, and `GetInput` reads the relevant output snapshot from those same contents. `getTokenCoroutine` finds the coroutine holding a token by its ID, or refuses an unknown or malformed ID.
The [submission definition](src/submit.rs) takes a decoded transaction, the signer keys authenticated by the envelope verifier, stored account nonces, and ledger state.
Every authenticated signer must have exactly one nonce, and each nonce must exceed the previous value for that key. An account without a stored nonce starts at zero. The definition rejects nonce entries for keys outside the authenticated signer list. [Native submission](../../starstream-ledger/src/server/http/mod.rs#L317)
It checks input uniqueness, live input availability, and continuation identity before committing.
A continued output preserves the original coroutine reference while the tip moves to the new output.
A continuation selects an input by its position in the transaction. Each input can continue into one output.
A rejected submission leaves account nonces, published outputs, live state, and the block log intact. An accepted submission commits the nonce updates with the transaction and appends one typed transaction action. The funding facet reads the same log to obtain block height and individual actions. [Submission corpus](kink/submit/FLOW.toml) · [Funding corpus](kink/funding/README.md)

The [native admission witness](kink/submit/native-admission.rs) starts a ledger from a signed setup transaction envelope, admitted as block 0, that creates two outputs. It first submits a duplicate continuation against those two inputs, then retries with valid continuations at the same nonce. The corresponding KINK cases check both refusal and successful publication with the expected coroutine tips. The witness invokes the native admission of the checkout in memory with decoded data and authenticated signer keys. [Native evidence](kink/native-evidence.toml#ordered_continuations)

The locked submission mutation batch kills both alternative policies. The original HTTP nonce case kills acceptance of an equal signer nonce, and the ordered-input case kills acceptance of two outputs continuing the same input. [Mutations](kink/submit/MUTATIONS.toml) · [Verdicts](kink/submit/kink.lock)

The [transaction contents](src/transaction.rs) hold ordered input references and output snapshots, ordered application events, nonces, and the signer disclosure set. Assembly, submission, and reads share the event type. A successful submission publishes these fields together under its digest. Event order, repeated events, ABI names, event names, and encoded parameter bytes are preserved. The native test compiles a script with declared events, publishes its transaction, decodes the stored `get-transaction` response, and verifies that a stale-nonce submission leaves the earlier record intact. [Native evidence](kink/native-evidence.toml#application_events)

The pinned server rejects nonempty proof-level `required_signers` at submission while that interface carries field values without public keys. The specification represents this observable rejection. [Native admission rule](../../starstream-ledger/src/server/http/mod.rs#L333)
Generic envelope and RPC framing, proof bytes and verification, and exact signed block envelope bytes remain open.
The native evidence record identifies the exact native ledger tests, at the pinned revision or in the checkout, and corresponding KINK cases. The width cases also exercise invalid decoded inputs that the native WIT type excludes. [Native evidence](kink/native-evidence.toml)

Run the ledger corpus from this directory using the configured KRS executable.

```sh
for corpus in kink kink/client kink/submit kink/wire; do
  "$KRS" kink query --corpus "$corpus" --lock "$corpus/kink.lock" --locked --no-explain
  "$KRS" kink coverage --corpus "$corpus" --tier 1 --depth 1
  "$KRS" kink check --corpus "$corpus" --locked
done
```
