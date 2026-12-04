# Score HTTP submission, lineage and live getters

The corpus replays the signed Score submissions from the pinned ledger HTTP test and the two `get-chips` calls between them. The native observer instruments the original component with Wizer, captures both genesis outputs, submits the original transactions through the ledger HTTP handler, and calls the real RPC endpoints. It authenticates submissions and checks exact native transaction readbacks and digests. [Original HTTP test](../../../../../../starstream-ledger/tests/ledger.rs#L98) · [Score source](../../../../../../examples/score.star)

The KRS observer runs the ordered funding and publication sequence to derive its installed contract registry, account nonce and block log. The pinned native ledger has genesis outputs. The KRS ledger has none, so the observer places the two captured genesis outputs in a fixture setup transaction, reads them back through it, and supplies the captured native transaction digests, method hashes, storage bytes and typed Wasm module snapshots to submission. The two successful transitions carry their returned account nonce, live map, published transactions, tips and blocks to later stages. The six original rejected submissions preserve that state. The comparison includes both decoded transaction readbacks, block heights 4 and 5, the coroutine tips, and normalized rejection reasons.

The fixture also resubmits the identical signed nonce-3 transaction after its first acceptance. The native handler returns HTTP 409 for the existing digest and keeps the original transaction envelope, block, account nonce, and three coroutine tips. KRS rejects the same decoded transaction as `already-exists` and preserves the full modeled ledger state.

The two getter references resolve through both the ledger live RPC interface and the historical output read. Each selected live snapshot must match the instance, declared method hashes, yield point and application storage of a checkpoint derived by running the canonical Score `example` in KRS. The guest restores that logical checkpoint independently for each call. It observes exactly one load, entry and return, with unchanged storage and no application events, then encodes the returned `u64` as wRPC result bytes. Both views produce `2a` for `get-chips`.

The ledger preserves the captured Wizer modules and lowered continuation fields. The original native test and observer also check raw HTTP headers, signed envelopes, and the native component codec. [Original assertion map](../../../../../starstream-ledger-krs/kink/publication/score-http/assertion-map.md)

The fixture transport argument in `FLOW.toml` commits the exact bytes of `native.json`. Both peers validate the SHA-256 in that argument. The native peer also reruns the pinned capture and compares it to the committed fixture.

Run from `semantics/starstream-krs` with the configured `KRS`, the pinned publication observer, and a writable `KRS_STAGE_CACHE_DIR`.

```sh
bun ../starstream-ledger-krs/kink/publication/build-native.ts /path/to/pinned/Starstream
leaf=integration/kink/score-runtime/http-live
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --locked
```
