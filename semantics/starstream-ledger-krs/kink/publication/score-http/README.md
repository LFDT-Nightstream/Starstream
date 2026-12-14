# Original Score publication transitions

The component comes from the exact pinned `examples/score.star` at revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
The existing pinned compiler uses the same single-source parse, check, compile and componentization calls as the original ledger test.
The source SHA-256 is `846dfd73eba0567c41caff7be98a47e544b15e07177d89c71f0fac0b9d4a2ff9` and the component SHA-256 is `2d20c7de85815c0a6ead182df326a94b8c0293caccbd5a5f564802d9095cfd6e`.

The native observer sends signed SDK requests to the in-memory HTTP handlers of the ledger built from the checkout. [Native revision](../../../../starstream-krs/native-revision.ts)
It uses the original admin key, network and funding amounts, including the repeated funding request at admin nonce 1.
KRS starts each publication from the independently observed account map and ordered block actions. The first request has no publisher record.
The same stored-component and typed RPC interface entry is used by ordinary publication and read.

| Case | Original lines | Native transition |
| --- | --- | --- |
| `unfunded-score` | 311–340 | The original signed nonce-1 publication returns HTTP 402 with the exact missing-account error. Native account and contract reads confirm absence, and the block history stays empty. |
| `fee-refusal` | 411–422 | The nonce-1 publication costs 10021 and only 9021 is available. Nonce advances from 0 to 1 while the balance, height and absent component stay unchanged. |
| `same-nonce-retry` | 423–427 | The repeated nonce-1 publication returns the stale-nonce refusal and preserves the preceding state. |
| `exact-fee-publish` | 455–518 | Funding the missing 1000 permits publication at nonce 2. The balance becomes 0 and the height advances from 2 to 3. The contract digest resolves to the exact 9886 submitted bytes. |

Every frame compares the exact block order by matching returned native block envelopes to recorded requests. For the successful frame the native observer also verifies block 2 contains the exact submitted envelope, block 3 is absent, and the default contract GET returns that envelope.
An additional native output named `score-progress` exposes the installed RPC interface through the ordinary endpoint.
The adapter decodes the actual binary WIT from that output to compare the stored typed signatures.
That output is created after the publication observations.
The separate native source test covers malformed Wasm, critical header refusal, and the original HTTP response headers.
Admin funding is native setup for this comparison.
The [assertion map](assertion-map.md) records every assertion in the original HTTP test and identifies the remaining decoded ledger and guest comparisons.

## Reproduce

Use the existing pinned component compiler from `kink/rpc-interface` and the native publication observer built from the checkout.
The commands run from `semantics/starstream-ledger-krs` with `KRS` configured.

```sh
bun kink/publication/build-native.ts
bun kink/publication/score-http/prepare.ts
"$KRS" kink emit --corpus kink/publication/score-http
"$KRS" kink compare --corpus kink/publication/score-http --locked --jobs 1
"$KRS" kink query --corpus kink/publication/score-http --locked
```
