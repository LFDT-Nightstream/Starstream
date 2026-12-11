---
sidebar_position: 6
---

# Ledger

`starstream node` runs a development Starstream ledger, and `starstream
ledger` is its client. Both are also available as the standalone
`starstream-ledger-node` and `starstream-ledger-cli` binaries, which take
the same arguments.

Coordination scripts run on the client: it executes the script locally,
snapshots every UTXO it constructs into a transaction output, and submits
the signed transaction. The ledger checks the inputs and records the
outputs.

:::warning

This is a development ledger, not a secure one. Anyone can spend any
unspent output except genesis outputs, which require the admin's
signature, and proofs are not checked. State is held in memory and is lost
when the node stops.

:::

## Quick start

From a checkout of the repository, compile the
[`require_hash_preimage` example](https://github.com/LFDT-Nightstream/Starstream/blob/main/examples/require_hash_preimage.star)
and the Rust library it imports:

```sh
cargo build --release --target wasm32-unknown-unknown -p sha256lib
starstream wasm -c examples/require_hash_preimage.star --output-component hash.wasm
DIGEST=$(starstream ledger digest hash.wasm)
```

Start a node whose genesis output is created by `create-hash` called with
`42`, which stores `sha256_u64(42)`:

```sh
cat > genesis.toml <<EOF
[[scripts]]
contract = "$DIGEST"
script = "create-hash"
args = ["42"]
EOF
starstream node --genesis genesis.toml --import hash.wasm
```

In another terminal, with `DIGEST` set as above, inspect the genesis
output and write the default admin key:

```sh
starstream ledger genesis
printf admin | sha256sum | cut -d' ' -f1 > admin.key
```

Spend the output with `consume-hash`, signed by the admin as genesis inputs
require. The contract is not published, so `--import` supplies it. A wrong
preimage traps, and nothing is submitted:

```sh
starstream ledger contract script call --key admin.key --import hash.wasm $DIGEST consume-hash :0 41
```

The right one is submitted, and also written to `tx.cbor`:

```sh
starstream ledger contract script call --key admin.key --import hash.wasm --output-transaction tx.cbor $DIGEST consume-hash :0 42
starstream ledger transaction show tx.cbor
```

## Running a node

```
starstream node [--network NETWORK] [--admin PUBKEY] [--addr ADDR]
                [--max-requests N] [--io-timeout SECONDS] [--fuel FUEL]
                [--shutdown-timeout SECONDS]
                [--cardano-block-height N] [--cardano-current-slot N]
                [--genesis PATH [--import PATH]...]
```

The WASI build of `starstream` has no `node` subcommand.

- **`--network`** (default `dev`): network identifier every envelope must
  be bound to.
- **`--admin`**: hex-encoded Ed25519 public key of the admin, who funds
  accounts and owns the genesis outputs. Defaults to the key whose private
  key is the SHA-256 digest of `admin`.
- **`--addr`** (default `[::]:9000`): address to serve the HTTP API on.
- **`--max-requests`** (default `65535`): maximum number of open
  connections and of concurrent requests. Further connections wait to be
  accepted, and excess requests get `503 Service Unavailable`.
- **`--io-timeout`** (default `30`): seconds a connection may stall before
  it is closed: waiting for a request head, between chunks of a request
  body (answered with `408 Request Timeout`), or writing a response. Only
  HTTP/1.1 is served.
- **`--fuel`** (default `1000000000`): fuel for each UTXO method call
  made over [`POST /rpc`](#post-rpc).
- **`--shutdown-timeout`** (default `10`): seconds to wait for in-flight
  requests on `SIGINT` or `SIGTERM`.
- **`--cardano-block-height`**, **`--cardano-current-slot`** (default `0`):
  values contracts observe through `starstream:std/cardano`.
- **`--genesis`**: TOML file listing coordination scripts whose outputs
  form the genesis UTXO set, in order. The scripts run once at startup and
  cannot take UTXO inputs. They are resolved from the `--import`ed
  contracts, which are not published:

  ```toml
  [[scripts]]
  contract = "bciq..." # digest of an `--import`ed contract
  script = "example"
  args = ["42"]        # WAVE-encoded, optional
  ```

`STARSTREAM_LOG` (`STARSTREAM_LEDGER_LOG` for the standalone binaries)
sets the log filter, `info` by default.

## Client

`starstream ledger` takes the global `--url` (default
`http://[::1]:9000/`, also set by `STARSTREAM_LEDGER_URL`) and
`--pool-idle-timeout` (default `15`, seconds an idle connection is kept for
reuse, shorter than the node's `--io-timeout`) options. `--key PATH` is a
file containing a hex-encoded Ed25519 private key. `--network` binds a
signed envelope to a network and defaults to the one reported by the
ledger. Digests are given as a base32-lower [multibase] sha2-256
[multihash].
`--pool-idle-timeout` and the `--prove` flag of `contract script call` need
the `tcp` and `proving` features, which the WASI build of `starstream` leaves
out.
Under WASI, `contract script call` runs the script with 1,000,000,000 units of
fuel.

- **`key generate`**: print a new private key; the public key is logged.
- **`digest <path>`**: print the digest of a file.
- **`account fund --key PATH [--network NETWORK] [--nonce N] <account>
  <amount>`**: credit an account (a hex-encoded public key), signed by the
  admin. `--nonce` defaults to the admin's last fund nonce plus one.
- **`account balance <account>`**, **`account nonce <account>`**: print the
  balance or the last publish or transaction nonce of an account.
- **`admin nonce`**: print the admin's last fund nonce.
- **`contract publish --key PATH [--network NETWORK] [--nonce N] <wasm>`**:
  publish a contract and print its digest. `--nonce` defaults to the
  account's last nonce plus one.
- **`contract script call [--key PATH [--network NETWORK] [--nonce N] |
  --simulate] [--import PATH]... [--output-transaction PATH]
  [--prove --fprime-package DIR --interleaving-package DIR [--small-package DIR]]
  [--cardano-block-height N] [--cardano-current-slot N] <digest> <script>
  [<arg>]...`**: run a coordination script locally and submit the
  resulting transaction, logging its digest. UTXO arguments are
  `[TRANSACTION]:INDEX` references, with an empty transaction for genesis;
  other arguments are WAVE. Prints the results as a WAVE tuple, with
  returned UTXOs replaced by their output index. `--import` resolves
  contracts from local files instead of the ledger, `--simulate` skips
  submission. `--nonce` defaults to the key's last nonce plus one.
  `--prove` attaches and verifies a proof. Automatic sizing is the default. Pass the F′ and
  interleaving package directories from the Nightstream revision pinned in
  `nightstream.rev`. After running `./scripts/fetch-nightstream`, see
  `.deps/nightstream/crates/pgl-runs/live/README.md` for package setup.
  Build the pinned emitter with `(cd .deps/nightstream/formal && lake build pgl-memory-package)`.
  The repository launcher finds that build. Installed binaries need
  `pgl-memory-package` on the prover’s trusted `PATH` for cache misses. The prover caches generated WASM packages in the
  `automatic` directory beside the interleaving package. The verifier uses
  installed packages by default. An optional `--small-package DIR` supplies a
  fixed fallback package.
- **`utxo call [--transaction DIGEST] <index> <method> [<arg>]...`**: call
  a method of an unspent output, discarding the resulting state, and print
  its results as WAVE.
- **`utxo wit [--transaction DIGEST] <index>`**: print the WIT of an
  unspent output's methods.
- **`coroutine tip [--transaction DIGEST] <index>`**: print the unspent
  output at the tip of the coroutine the output created, as
  `[TRANSACTION]:INDEX`.
- **`block height`**: print the block height.
- **`block get <height>`**: print the envelopes of a block, hex-encoded,
  one per line.
- **`network name`**: print the network the ledger accepts envelopes for.
- **`genesis`**, **`transaction get <digest>`**, **`transaction show
  <path>`**: print the genesis outputs, a transaction on the ledger, or one
  written by `--output-transaction`, as TOML. Genesis inputs have no
  `transaction` key.

### Verifying only the interleaving

Rust callers can enable the `pgl` feature of `starstream-interleaving-prover` and
use `proving::standalone::{InterleavingProver, InterleavingVerifier}`. Both take
a trusted `ProofConfig` and the F′ and interleaving package directories.

Call `prove` with the trace, statement, and expected coroutine roots, or call
`prove_with_finalized_roots` to obtain the roots from the checked finalization
rows. Transfer the compressed proof with `to_bytes` and `from_bytes`. Supply the
verifier with the independently expected method dictionary, statement, and roots.
A consumer verifying the entire transaction must also verify the WASM executions
and match their terminal communication roots to these roots.

## Model

- **Digests.** Contracts are identified by the SHA-256 digest of their
  Wasm, transactions by that of the CBOR-encoded transaction message,
  independent of who signed it. Digests are written as a [multibase]
  sha2-256 [multihash] in base32-lower (`b` followed by 55 characters
  from a–z and 2–7), and the ledger accepts no other spelling.
  Transactions carry the binary multihash, and the wRPC API the raw 32
  bytes.
- **Accounts.** An Ed25519 public key with a balance and a nonce, credited
  only by the admin. Funding creates an account, and so does signing a
  transaction, with a zero balance. Publishing costs one unit per envelope
  byte.
- **Nonces.** Each fund and publish carries a nonce, and a transaction one
  per signer, which must be greater than the last one its signer used, so
  the first is at least `1`. The admin's fund nonces are counted
  separately from its account's publish and transaction nonces. A publish
  rejected for an insufficient balance still uses up its nonce; a rejected
  transaction does not.
- **UTXOs.** Transaction outputs, referenced as `(transaction, index)`; a
  missing transaction refers to the genesis outputs. Spent outputs are
  removed.
- **Coroutines.** An output either creates a coroutine, identified by that
  output's reference, or continues the coroutine of the transaction input
  its `input` field indexes. An input whose `main fn` returns during the
  transaction is consumed and has no such output, which ends its
  coroutine. The ledger tracks the unspent output at the tip of each
  coroutine.
- **Blocks.** Every accepted envelope is a new block, so the block height
  is the number of accepted envelopes. Block `1` holds the first one;
  height `0` is genesis, whose outputs are queried separately.

## HTTP API

CORS is permissive: any origin and request header other than
`Authorization` is allowed and all response headers are exposed, so
browser pages on any origin can use the API. `OPTIONS` on the paths
below answers with the methods each one allows, and preflights may be
cached for a day. Requests carry no credentials; writes are authorized by
their signed envelopes.

### `POST /rpc`

Dispatched on `Content-Type`: `application/cose` submits an
[envelope](#envelopes), `application/vnd.bytecodealliance.wrpc` is a wRPC
invocation. Any other type is `415 Unsupported Media Type`, a malformed one
`400 Bad Request`.

A wRPC invocation body is the wRPC invocation header naming the instance
and function, followed by the wRPC frames with the parameters. The
response body is the wRPC frames with the results. Unknown functions are
`404 Not Found`. The response starts once the results are ready and the
rest of the request is received, so a request body carrying data after its
parameters is `400 Bad Request`, and one stalling after them
`408 Request Timeout`. The ledger queries are described by
[`starstream-ledger/wit/ledger.wit`](https://github.com/LFDT-Nightstream/Starstream/blob/main/starstream-ledger/wit/ledger.wit):

| Instance                        | Function          | Returns                                         |
| ------------------------------- | ----------------- | ----------------------------------------------- |
| `starstream:ledger/account`     | `get-balance`     | the balance of an account                       |
| `starstream:ledger/account`     | `get-nonce`       | the last publish or transaction nonce           |
| `starstream:ledger/admin`       | `get-nonce`       | the admin's last fund nonce                     |
| `starstream:ledger/block`       | `get-height`      | the block height                                |
| `starstream:ledger/block`       | `get-block`       | the envelopes of a block, `none` for height `0` |
| `starstream:ledger/contract`    | `get-envelope`    | the publish envelope of a contract              |
| `starstream:ledger/contract`    | `get-wasm`        | the Wasm of a contract                          |
| `starstream:ledger/transaction` | `get-envelope`    | the envelope of a transaction                   |
| `starstream:ledger/transaction` | `get-transaction` | the decoded transaction                         |
| `starstream:ledger/coroutine`   | `get-tip`         | the unspent output at the tip of a coroutine    |
| `starstream:ledger/genesis`     | `get-outputs`     | the genesis outputs, including spent ones       |
| `starstream:ledger/network`     | `get-name`        | the network envelopes must be bound to          |

Accounts are identified by their raw 32-byte public key, contracts and
transactions by their raw 32-byte digest. Lookups return a `get-error` of
`not-found`, or `malformed` for an invalid key.

Instance `starstream:ledger/utxo`, function `<method>`, sent to
`/rpc?index=INDEX[&transaction=DIGEST]`, calls `<method>` with its own
parameters on the unspent output `INDEX` of transaction `DIGEST` (genesis
without `transaction`), discarding the resulting state. A missing output,
contract or method is `404 Not Found`; a trap, including running out of
fuel, is `422 Unprocessable Entity`. Envelopes and the functions above
take no query: sent with one, they are `400 Bad Request`.

### `GET /rpc`

Serves the WIT of `POST /rpc` invocations, for generating wRPC bindings,
e.g. with `wit-bindgen-wrpc`:

- without a query, the ledger queries;
- with `?index=INDEX[&transaction=DIGEST]`, the `utxo` interface of that
  unspent output, invoked at the same URL. For the
  [score example](https://github.com/LFDT-Nightstream/Starstream/blob/main/examples/score.star):

  ```wit
  package starstream:ledger;

  interface utxo {
    get-chips: func() -> u64;
    plus-chips: func(chips2: u64);
    // ...
  }
  ```

Responds with WIT text by default, or Wasm for
`Accept: application/wasm`.

### `GET /contracts/<digest>`, `GET /transactions/<digest>`

The publish or transaction envelope as `application/cose`, byte for byte
as accepted, so it can be re-verified offline. Contracts also serve their
Wasm for `Accept: application/wasm`.

### Envelopes

Envelopes are canonically encoded COSE (RFC 9052) `COSE_Sign1` or
`COSE_Sign` messages of at most 16 MiB. Each signature has a protected
EdDSA `alg` and a protected `kid` holding the signer's raw 32-byte public
key, no unprotected or critical headers, and empty external AAD. The
payload is a CBOR array `[network, context, message]`:

| `context` | Message     | Encoding                                          | Success               |
| --------- | ----------- | ------------------------------------------------- | --------------------- |
| `0`       | fund        | `[nonce, account: bytes(32), amount]`             | `200 OK`              |
| `1`       | publish     | `[nonce, wasm: bytes]`                            | `201 Created`, digest |
| `2`       | transaction | `[inputs, outputs, events, proof: bytes, nonces, required_signers: [u64]]` | `201 Created`, digest |

- **Fund** is signed by the admin alone and creates the account if needed.
- **Publish** has one signer with an account. The Wasm must be a component
  whose UTXO methods are synchronous and take and return only booleans,
  integers, and options, results and tuples of them.
- **Transaction** has any number of unspent inputs
  `[transaction: multihash / null, index]`, `null` referring to genesis,
  none of them duplicated, outputs whose `contract` is a `multihash`, and
  `nonces`, a map from `key: bytes(32)` to nonce, with keys in strictly
  ascending order and exactly one nonce per signer. A `multihash` is the
  bytes of a binary sha2-256 multihash: `0x12 0x20` and the 32-byte digest.
  Spending a genesis output requires the admin's signature. Each input is
  continued by at most one output, which keeps the input's contract and
  instance.
  Script calls collect required signer IDs during execution. The ledger rejects
  nonempty requirements until the contract ABI can represent envelope public keys.

Errors are plain text: `400` for a malformed request or another network,
`401` for a bad signature, `402` for a missing account or insufficient
balance, `403` for a missing admin signature, `404` for a missing or spent
input, `408` for a stalled body, `409` for a stale nonce or an existing
contract or transaction, and `413` for an oversized envelope.

## Piecewise proofs

`PglTransactionProver::prove_pieces` splits each WASM run into two pieces.
The joint argument checks both pieces against their shared midpoint, in captured
run order, followed by the interleaving. A coordinator and two UTXOs therefore
use seven proof statements. The first run belongs to the entry coordinator.
The current compression limit of 64 statements allows up to 31 WASM runs,
subject to the circuit and transaction limits.

Piecewise proving requires one two-step segment per WASM run and a single-block
interleaving segment. Automatic and Smallest use the Medium WASM circuit for
this format. Ordinary transaction proofs use the selected WASM profile as usual.

## Running the proof regressions

Fetch the pinned dependency and prepare the trusted packages using
`.deps/nightstream/crates/pgl-runs/live/README.md`. Set `PGL_LIVE_FPRIME`,
`PGL_LIVE_INTERLEAVING`, `PGL_LIVE_SMALL`, `PGL_LIVE_AUTOMATIC_DIR`, and
`PGL_LIVE_MEMORY_EMITTER` to the corresponding package, cache, and emitter
paths. From the workspace root, run the proof cases serially in release mode.

```sh
cargo test --locked --release -p starstream-ledger --features proving --test proving transactions_prove_and_verify -- --ignored --test-threads=1
cargo test --locked --release -p starstream-proving-runtime --test coordinator_calls cross_instance_payment_proof_round_trip -- --ignored
cargo test --locked --release -p starstream-proving-runtime --test runtime_e2e minted_payment_proof_round_trip -- --ignored
cargo test --locked --release -p starstream-proving-runtime --test runtime_e2e two_utxo_proofs -- --ignored
cargo test --locked --release -p starstream-proving-runtime --test runtime_e2e minimal_method_call -- --ignored --test-threads=1
PGL_PARALLEL_SEGMENTS=1 cargo test --locked --release -p starstream-proving-runtime --test rayon_proving -- --ignored
cargo test --locked --release -p starstream-interleaving-prover --features pgl signed_transaction_proof_round_trip -- --ignored
```

[multibase]: https://github.com/multiformats/multibase
[multihash]: https://github.com/multiformats/multihash
