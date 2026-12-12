# Starstream ledger KRS

This workspace models the repository’s native Starstream ledger.
The `read` definition consumes decoded output references, transaction digests, and contract digests.
It returns a UTXO snapshot, published transaction contents, component bytes, or a lookup failure.
Transaction references and contract digests must contain exactly 32 bytes when present. Output indices and previous-input indices must fit in `u32`. The client checks these constraints before providing a snapshot for guest hydration. [Ledger WIT](../../starstream-ledger/wit/ledger.wit)

The lookup follows the [native ledger client](../../starstream-ledger/src/client/http/mod.rs#L271).
The client reads the published transaction or genesis outputs by index.
Submission separately uses the server’s live output set and coroutine tip index.
A ledger client may therefore load published state that the server later refuses as a spent input. [Native submission and publication](../../starstream-ledger/src/server/http/mod.rs#L375)

The [snapshot terms](src/snapshot.rs) carry storage bytes, method hashes, module state, and any previous-input index from the [native transaction output](../../starstream-ledger/src/lib.rs#L101).
The coordination-script host uses that state to prepare guest resource handles. [Native coordination-script call](../../starstream-ledger/src/client/runtime/mod.rs#L177)
Starstream KRS continues to own guest interpretation, and each ledger host owns lookup and submission. [Architecture map](../starstream-krs/docs/architecture.html#transaction-mode)

## Transaction references on the wire

The [wire definition](src/wire.rs) converts the two fields in a native CBOR `TransactionInput` to and from the decoded output reference used by `read` and `client`. A null transaction field selects genesis. A transaction digest field contains the canonical SHA-256 multihash `12 20` followed by 32 digest bytes. The codec rejects the wrong algorithm or length, truncated or trailing bytes, and nonminimal variable-length integers. The output index must fit in `u32`. [Native transaction input](../../starstream-ledger/src/lib.rs) · [Native digest codec](../../starstream-types/src/digest.rs)

The [wire corpus](kink/wire/FLOW.toml) checks exact decoded references, exact encoded field values, and rejection of malformed fields. The KRS entry point consumes the CBOR field values. Full CBOR message framing and textual multibase identifiers remain outside this facet.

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

The [ledger runtime catalog](wit-bindings.ts) exposes the public-key record and `assert-transaction-signed-by` function from the native guest-facing ledger WIT. The checker uses the record shape for an imported `PublicKey` and the function signature for the typed runtime call. [Canonical typecheck corpus](../starstream-krs/typecheck/kink/FLOW.toml)

## Starting a ledger

The [genesis facet](src/genesis.rs) selects the decoded contract digest for each script from the startup import map.
The embedding executes the selected component with its script and arguments, then supplies the corresponding guest result.
The ledger appends script outputs in order and publishes them when the schedule completes.
An absent import or failed script leaves genesis unpublished.
The existing `read` facet consumes the resulting output vector.
[Native startup](../../starstream-ledger/src/server/genesis.rs) · [Native script execution](../../starstream-ledger/src/genesis.rs) · [Genesis corpus](kink/genesis/FLOW.toml)

## Binding a declared transaction statement

The [statement definition](src/statement.rs) binds assembled transactions to backend-observed declarations. It checks ordered input references and statement outputs against the loaded inputs and stored outputs. It relates lineage, storage commitments, capabilities, and signer IDs while retaining the transaction's application event list. The original two-UTXO handoff cases use commitments observed from the native ledger before proving.
The `Bind.entry_resources` witness records the invocation’s four public resource IDs independently of `Declared.resource_ids`.
The declaration must preserve their order. Each lane must be zero or encode a loaded UTXO as `(input_index << 2) | 1`.
The ledger statement has no token inputs.
The frozen pre-proof fixtures predate this field, so their paired `[1, 5, 0, 0]` vectors are synthetic.
A separate permutation control reverses both vectors, then reverses only one to test the comparison. [Statement corpus](kink/statement/FLOW.toml)

## Token ownership boundary

The pinned ledger WIT carries UTXO input references and output snapshots. The ledger client loads a UTXO for each such reference. For a component with a typed token import, the client can resolve the importing component's declared dependency by digest. That lookup supplies executable component code. [Ledger WIT](../../starstream-ledger/wit/ledger.wit) · [Native client loading](../../starstream-ledger/src/client/runtime/mod.rs#L118)

The guest runtime and interleaver own token loading, attaching, and finalization. Their proof statement gives input tokens transaction-local IDs by position, orders output tokens by ID, and associates each token with its owning UTXO and committed storage. The pinned ledger proof bridge supplies empty token lists. Token persistence and admission require a native ledger input and output representation. [Native proof statement](../../starstream-interleaving-spec/src/trace.rs#L303) · [Ledger proof bridge](../../starstream-ledger/src/client/runtime/transaction_proof.rs#L224)

## Reading and submitting

The [funding corpus](kink/funding/FLOW.toml) works over authenticated signer aliases and literal recipient bytes.
The KRS funding rules check recipient width and assume a valid, non-weak Ed25519 key at that width.
The native oracle forwards the exact recipient bytes to the ledger, including for setup blocks and readback.
The native-only control `funding_recipient_is_literal_even_when_no_signing_key_is_known` checks rejection of a weak key and acceptance of a valid recipient outside the signer catalog.

The [publication corpus](kink/publication/FLOW.toml) takes a validated component, its digest, the derived RPC policy result, the payer, and the ordered block history. It looks up the payer in the same account map used by funding. The original Score case receives an absent-account refusal before funding. Successful publication updates nonce and balance, stores the component, and appends its digest to the block history. The package-cycle and unsupported-method cases also compare state against the pinned in-memory ledger.

The [RPC interface corpus](kink/rpc-interface/FLOW.toml) uses the live output index produced by submission and the typed component entry stored by publication. The original output resolves to its ordered interface before a spend. The same reference is absent after the spend, while historical reads retain its published snapshot.

The [read corpus](kink/read/FLOW.toml) specifies successful genesis and transaction resolution and distinct failures for a missing transaction and a missing output. `GetGenesis` returns the complete ordered genesis vector. `GetTransaction` returns the published contents, and `GetInput` reads the relevant output snapshot from those same contents.
The [submission definition](src/submit.rs) takes a decoded transaction, the signer keys authenticated by the envelope verifier, stored account nonces, and ledger state.
Every authenticated signer must have exactly one nonce, and each nonce must exceed the previous value for that key. An account without a stored nonce starts at zero. The definition rejects nonce entries for keys outside the authenticated signer list. [Native submission](../../starstream-ledger/src/server/http/mod.rs#L317)
It checks input uniqueness, live input availability, genesis authorization, and continuation identity before committing. A genesis input requires the configured admin key among the authenticated signers.
A continued output preserves the original coroutine identity while the tip moves to the new output.
The `IDENTITIES` input defaults to `ByReference` for fixtures that abstract coroutine identities as creation references.
For native identity checks, `Supplied` carries a trusted creation seed and one `Id { seed, index }` per output.
Use concrete IDs in the initial live set and tip keys for that mode.
Fresh outputs may skip creation indices and must use the current seed with distinct indices.
Continued outputs must retain the exact seed and index of the input.
The submit oracle verifies the expected seed against the signed nonce map and sends the supplied IDs through native validation.
Its concrete identity setup currently covers genesis inputs.
The historical snapshot projection omits the identity metadata. Use live outputs and tips to inspect it.
A continuation selects an input by its position in the transaction. Each input can continue into one output.
A rejected submission leaves account nonces, published outputs, live state, and the block log intact. An accepted submission commits the nonce updates with the transaction and appends one typed transaction action. The funding facet reads the same log to obtain block height and individual actions. [Submission corpus](kink/submit/FLOW.toml) · [Funding corpus](kink/funding/FLOW.toml)

[LedgerSession](session.ts) carries the five returned submit state cells across calls, including failed submissions. It supplies the actual published and live maps to the read definition.
Run `bun test session.test.ts` to check late rejection, retry, historical lookup and loss of spendability.
The Rust oracle test `skipped_creation_index_survives_late_rejection_and_retry` checks native tips, height, block prefix, publication, balance and nonce using one ledger.

The submission mutation batch kills alternative admission policies (including equal signer nonce acceptance and duplicate continuations of the same input). [Mutations](kink/submit/MUTATIONS.toml)

The [transaction contents](src/transaction.rs) hold ordered input references and output snapshots, ordered application events, nonces, and the signer disclosure set. Assembly, submission, and reads share the event type. A successful submission publishes these fields together under its digest. Event order, repeated events, ABI names, event names, and encoded parameter bytes are preserved.

The pinned server rejects nonempty proof-level `required_signers` at submission while that interface carries field values without public keys. The specification represents this observable rejection. [Native admission rule](../../starstream-ledger/src/server/http/mod.rs#L333)
Generic envelope and RPC framing, proof bytes and verification, and exact signed block envelope bytes remain open.

Run all 9 canonical ledger corpora from `semantics/starstream-ledger-krs/` using the configured KRS executable:

```sh
for corpus in \
  kink/client \
  kink/funding \
  kink/genesis \
  kink/publication \
  kink/read \
  kink/rpc-interface \
  kink/statement \
  kink/submit \
  kink/wire; do
  "$KRS" kink emit --corpus "$corpus" --check
  "$KRS" kink run --corpus "$corpus" --baselines-only
  "$KRS" kink coverage --corpus "$corpus" --tier 1 --depth 1
  "$KRS" kink check --corpus "$corpus"
done
```
