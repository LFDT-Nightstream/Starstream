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
unspent output, and proofs are not checked. State is held in memory and is
lost when the node stops, unless exported with
[`state export`](#restarting-a-node).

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

Write the default admin key, whose public key is `ADMIN`, and sign the
envelopes of the initial ledger state with `--sign-only`, giving
`--network` and `--nonce` explicitly, so that no node is needed: the
admin funding its own account, and a call of `create-hash` with `42`,
which creates an output storing `sha256_u64(42)` and prints its index.
The contract is not published, so `--import` supplies it. Compute the
digest of the transaction from its encoding:

```sh
printf admin | sha256sum | cut -d' ' -f1 > admin.key
ADMIN=de7f5ec1c84e76a930b476df44f310c585274a17af4371a23fc9cf3ce9b618f7
starstream ledger account fund --key admin.key --network dev --nonce 1 --output-envelope fund.cose --sign-only $ADMIN 1000000
starstream ledger contract script call --key admin.key --network dev --nonce 1 --import hash.wasm --output-envelope create.cose --sign-only --output-transaction create.cbor $DIGEST create-hash 42
TX=$(starstream ledger digest create.cbor)
```

Pack the envelopes into `state.bin`, an initial ledger state, and start a
node from it, which admits them as block `0`:

```sh
starstream ledger state pack --output state.bin fund.cose create.cose
starstream node --state state.bin
```

In another terminal, with `DIGEST` and `TX` set as above, spend the
output with `consume-hash`. A wrong preimage traps, and nothing is
submitted:

```sh
starstream ledger contract script call --key admin.key --import hash.wasm $DIGEST consume-hash $TX:0 41
```

The right one is submitted, and also written to `tx.cbor`:

```sh
starstream ledger contract script call --key admin.key --import hash.wasm --output-transaction tx.cbor $DIGEST consume-hash $TX:0 42
starstream ledger transaction show tx.cbor
```

## Running a node

```
starstream node [--state PATH] [--network NETWORK] [--admin PUBKEY] [--addr ADDR]
                [--max-requests N] [--io-timeout SECONDS] [--fuel FUEL]
                [--allow-unprovable]
                [--shutdown-timeout SECONDS]
                [--cardano-block-height N] [--cardano-current-slot N]
```

The WASI build of `starstream` has no `node` subcommand.

- **`--state`**: file holding the initial ledger state, the
  [component model value encoding][cm-values] of a `list<list<list<u8>>>`
  of blocks from height `0`, each a list of signed
  [envelopes](#envelopes). The node admits the envelopes of each block in
  order, as if they were posted, as one block, and fails to start if one
  is rejected or a block is empty. Without it, the ledger starts with no
  blocks.
  `starstream ledger state pack` and `state export` write one.
- **`--network`** (default `dev`): network identifier every envelope must
  be bound to.
- **`--admin`**: hex-encoded Ed25519 public key of the admin, who funds
  accounts. Defaults to the key whose private key is the SHA-256 digest of
  `admin`.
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
- **`--allow-unprovable`**: accept contracts the proof system cannot prove
  yet. Off by default: publishing such a contract answers `400 Bad Request`.
- **`--shutdown-timeout`** (default `10`): seconds to wait for in-flight
  requests on `SIGINT` or `SIGTERM`.
- **`--cardano-block-height`**, **`--cardano-current-slot`** (default `0`):
  values contracts observe through `starstream:std/cardano`.

`STARSTREAM_LOG` (`STARSTREAM_LEDGER_LOG` for the standalone binaries)
sets the log filter, `info` by default.

### Restarting a node

To restart a node from where it stopped, export its blocks before
stopping it, and start the new node from them with the same
`--network` and `--admin`. It serves the same blocks:

```sh
# stop sending envelopes, then:
starstream ledger state export --output state.bin
# stop the node, then:
starstream node --state state.bin
```

Envelopes admitted after the export are lost when the node stops, and
their nonces are accepted again.

## Client

`starstream ledger` takes the global `--url` (default
`http://[::1]:9000/`, also set by `STARSTREAM_LEDGER_URL`) and
`--pool-idle-timeout` (default `15`, seconds an idle connection is kept for
reuse, shorter than the node's `--io-timeout`) options. `--key PATH` is a
file containing a hex-encoded Ed25519 private key. `--network` binds a
signed envelope to a network and defaults to the one reported by the
ledger. `--output-envelope PATH` also writes the signed envelope to a
file. `--sign-only` only writes it, without submitting it, for example to
build an initial ledger state. It requires `--network`, `--nonce` and
`--output-envelope`. `contract script call --sign-only` still reads UTXO
inputs and contracts that are not `--import`ed from the ledger.
Digests are given as a base32-lower [multibase] sha2-256 [multihash].
`--pool-idle-timeout` and the `--prove` flag of `contract script call` need
the `tcp` and `proving` features, which the WASI build of `starstream` leaves
out.
Under WASI, `contract script call` runs the script with 1,000,000,000 units of
fuel.

- **`key generate`**: print a new private key; the public key is logged.
- **`digest <path>`**: print the digest of a file.
- **`account fund --key PATH [--network NETWORK] [--nonce N]
  [--output-envelope PATH [--sign-only]] <account> <amount>`**: credit an
  account (a hex-encoded public key), signed by the admin. `--nonce`
  defaults to the admin's last fund nonce plus one.
- **`account balance <account>`**, **`account nonce <account>`**: print the
  balance or the last publish or transaction nonce of an account.
- **`admin nonce`**: print the admin's last fund nonce.
- **`contract publish --key PATH [--network NETWORK] [--nonce N]
  [--output-envelope PATH [--sign-only]] <wasm>`**: publish a contract and
  print its digest. `--nonce` defaults to the account's last nonce plus one.
- **`contract script call --key PATH [--network NETWORK] [--nonce N]
  [--output-envelope PATH [--sign-only]] [--import PATH]...
  [--output-transaction PATH] [--cardano-block-height N]
  [--cardano-current-slot N] <digest> <script> [<arg>]...`**: run a
  coordination script locally and submit the resulting transaction, or
  only write its envelope with `--sign-only`, logging its digest. UTXO
  arguments are `TRANSACTION:INDEX` references; other arguments are
  WAVE. Prints the results as a WAVE tuple, with returned UTXOs replaced
  by their output index. `--import` resolves contracts from local files
  instead of the ledger. `--nonce` defaults to the key's last nonce plus
  one and is resolved before the script runs, since it determines the
  coroutine IDs.
- **`utxo call <transaction> <index> <method> [<arg>]...`**: call a method
  of an unspent output, discarding the resulting state, and print its
  results as WAVE.
- **`utxo wit <transaction> <index>`**: print the WIT of an unspent
  output's methods.
- **`coroutine tip <seed> <index>`**: print the unspent output at the tip
  of the coroutine with that ID, as `TRANSACTION:INDEX`.
- **`block height`**: print the number of blocks.
- **`block get <height>`**: print the envelopes of a block, hex-encoded,
  one per line.
- **`network name`**: print the network the ledger accepts envelopes for.
- **`state pack --output PATH <envelope>...`**: write a ledger state for
  `starstream node --state` holding the signed envelopes written by
  `--output-envelope`, in order, as one block. The envelopes are parsed
  and their signatures checked; the node admits them when it starts.
- **`state export --output PATH`**: write a ledger state holding every
  block of the ledger, in order.
- **`transaction get <digest>`**, **`transaction show <path>`**: print a
  transaction on the ledger, or one written by `--output-transaction`, as
  TOML.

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
  separately from its account's publish and transaction nonces. A rejected
  envelope does not use up its nonce.
- **UTXOs.** Transaction outputs, referenced as `(transaction, index)`.
  Spent outputs are removed.
- **Coroutines.** An output either creates a coroutine or continues the
  coroutine of the transaction input its `input` field indexes, and
  carries the coroutine's ID `(seed, index)`. The seed is the SHA-256 of
  the transaction's nonces, each key followed by its nonce as a
  little-endian u64, in ascending key order, and the index counts the
  coroutines the transaction created, including ones it also ended, so it
  may skip values.
  An input whose `main fn` returns during the transaction is consumed and
  has no such output, which ends its coroutine. The ledger tracks the
  unspent output at the tip of each coroutine. A UTXO sees its coroutine
  ID through `utxo-context`: `coroutine-id-self-seed0` to
  `coroutine-id-self-seed3` return the seed as four little-endian u64
  words, word 0 holding bytes 0..8, and `coroutine-id-self-index` the
  index.
- **Blocks.** Every accepted posted envelope is a new block, and every
  block of the initial state is one block holding its envelopes. Block `0`
  is the first one.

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
| `starstream:ledger/block`       | `get-height`      | the number of blocks                            |
| `starstream:ledger/block`       | `get-block`       | the envelopes of a block                        |
| `starstream:ledger/contract`    | `get-envelope`    | the publish envelope of a contract              |
| `starstream:ledger/contract`    | `get-wasm`        | the Wasm of a contract                          |
| `starstream:ledger/transaction` | `get-envelope`    | the envelope of a transaction                   |
| `starstream:ledger/transaction` | `get-transaction` | the decoded transaction                         |
| `starstream:ledger/coroutine`   | `get-tip`         | the unspent output at the tip of a coroutine    |
| `starstream:ledger/network`     | `get-name`        | the network envelopes must be bound to          |

Accounts are identified by their raw 32-byte public key, contracts and
transactions by their raw 32-byte digest. Lookups return a `get-error` of
`not-found`, or `malformed` for an invalid key.

Instance `starstream:ledger/utxo`, function `<method>`, sent to
`/rpc?transaction=DIGEST&index=INDEX`, calls `<method>` with its own
parameters on the unspent output `INDEX` of transaction `DIGEST`,
discarding the resulting state. A missing output,
contract or method is `404 Not Found`; a trap, including running out of
fuel, is `422 Unprocessable Entity`. Envelopes and the functions above
take no query: sent with one, they are `400 Bad Request`.

### `GET /rpc`

Serves the WIT of `POST /rpc` invocations, for generating wRPC bindings,
e.g. with `wit-bindgen-wrpc`:

- without a query, the ledger queries;
- with `?transaction=DIGEST&index=INDEX`, the `utxo` interface of that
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
  `[transaction: multihash, index]`, none of them duplicated, outputs
  whose `contract` is a `multihash` and whose `coroutine` is
  `[seed: multihash, index]`, and `nonces`, a map from `key: bytes(32)` to
  nonce, with keys in strictly ascending order and exactly one nonce per
  signer. A `multihash` is the bytes of a binary sha2-256 multihash:
  `0x12 0x20` and the 32-byte digest. Each input is continued by at most
  one output, which keeps the input's contract, instance and coroutine.
  The other outputs create coroutines with the transaction's seed, with
  distinct indices.
  Script calls collect required signer IDs during execution. The ledger rejects
  nonempty requirements until the contract ABI can represent envelope public keys.

Errors are plain text: `400` for a malformed request or another network,
`401` for a bad signature, `402` for a missing account or insufficient
balance, `403` for a missing admin signature, `404` for a missing or spent
input, `408` for a stalled body, `409` for a stale nonce or an existing
contract or transaction, and `413` for an oversized envelope.

## Native proof packages

The native prover defaults to `ProofEngine::Optimized`. On an Apple Silicon Mac, enable the `starstream-proving-runtime/metal` Cargo feature and pass `ProofEngine::Metal` to `TransactionProver::new` to require GPU execution of the compression sum-check for every WASM and interleaving proof. A missing Metal device or a failed GPU operation returns a proving error. Witness preparation and proof verification run on the host. Selecting `ProofEngine::Cuda` returns an unsupported-engine error.

The prover and verifier load trusted circuit packages from local directories.
Use the pinned Nightstream library for proving and verification. Build the
segmented memory emitter separately from the official revision below. Its
[package hashes](https://github.com/LFDT-Nightstream/Nightstream/blob/b7ebe191b4124cd31d50e1cf1eea7e88e7d42e47c87100631255f744a3a5de7d/vectors/memory_package/blocks.json)
cover the 37-word interleaving circuit. Nightstream's newer whole-run emitter
uses a different layout. The prover selects a WASM size for each instance. Install each size
you expect to prove or verify.

```sh
./scripts/fetch-nightstream
nightstream_dir="$PWD/.deps/nightstream"
package_dir="$PWD/target/nightstream-packages"
export PGL_LIVE_FPRIME="$nightstream_dir/vectors/lane_package_v2"
export PGL_LIVE_INTERLEAVING="$package_dir/interleaving"
export PGL_LIVE_MICRO="$package_dir/micro" PGL_LIVE_SMALL="$package_dir/small"
export PGL_LIVE_MEDIUM="$package_dir/medium" PGL_LIVE_LARGE="$package_dir/large"

(
    set -e
    revision=b7ebe191b4124cd31d50e1cf1eea7e88e7d42e47c87100631255f744a3a5de7d
    git -C "$nightstream_dir" fetch --depth=1 https://github.com/LFDT-Nightstream/Nightstream.git "$revision"
    mkdir -p "$package_dir/emitter"
    git -C "$nightstream_dir" archive "$revision" formal | tar -x -C "$package_dir/emitter"
    cd "$package_dir/emitter/formal"
    lake build pgl-memory-package
    emitter=.lake/build/bin/pgl-memory-package
    mkdir -p "$PGL_LIVE_INTERLEAVING"
    "$emitter" interleaving 37 "$PGL_LIVE_INTERLEAVING"
    for size in micro small medium large; do
        mkdir -p "$package_dir/$size"
        "$emitter" "$size" 47 "$package_dir/$size" 1
    done
)
```

The standalone `transaction_proof_round_trip` regression uses three rows per
batch. Generate its trusted package separately from the ledger's 16-row batch
package, then run both standalone proof regressions.

```sh
export PGL_TEST_INTERLEAVING_BATCH3="$package_dir/interleaving-batch3"
emitter="$PWD/scripts/interleaving-package.lean"
(cd "$package_dir/emitter/formal" && lake env lean --run "$emitter" "$PGL_TEST_INTERLEAVING_BATCH3" 9 13 168 8 8)
cargo test --locked --release -p starstream-interleaving-prover transaction_proof_ -- --ignored --test-threads=1
```

For an interleaving benchmark with custom limits, pass the geometry of the
locally selected `ProofConfig` to this emitter in the order `r mu b_ops n s_max`.
Set `PGL_LIVE_INTERLEAVING` to the generated directory for that benchmark run.

[cm-values]: https://github.com/WebAssembly/component-model/blob/main/design/mvp/Binary.md#-value-definitions
[multibase]: https://github.com/multiformats/multibase
[multihash]: https://github.com/multiformats/multihash
